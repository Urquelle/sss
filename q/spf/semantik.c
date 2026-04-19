#include "spf/semantik.h"
#include "bis/paar.h"
#include "bis/feld.h"
#include "bis/stapel.h"
#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/diagnostik.h"
#include "spf/lexer.h"
#include "spf/operand.h"
#include "spf/syntax.h"
#include "spf/schlüsserwörter.h"

#include <assert.h>

g32 global_semantik_markierung_index = 0;
// INFO: pair<weiter_markierung, raus_markierung>
BIS_stapel_t global_markierungen;

#define SSS_HAUPTMETHODE "Ausführen"

SPF_semantik_t*
spf_semantik(BIS_speicher_t* speicher, SPF_syn_asb_t* asb, SPF_sem_zone_t* system /* = NULL */, SPF_sem_zone_t* global /* = NULL */)
{
    SPF_semantik_t* erg = speicher->Anfordern(speicher, sizeof(SPF_semantik_t));
    spf_semantik_init(speicher, erg, asb, system, global);
    return erg;
}

void
spf_semantik_init(BIS_speicher_t* speicher, SPF_semantik_t* semantik,
    SPF_syn_asb_t* asb,
    SPF_sem_zone_t* system /* = NULL */,
    SPF_sem_zone_t* global /* = NULL */)
{
    semantik->syn_asb = asb;
    semantik->system = system;
    semantik->global = global;
    semantik->zone = semantik->global;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->schablonen = bis_feld_zgr(speicher, sizeof(SPF_syn_knoten_t));
    semantik->hauptmethode = NULL;
}

SPF_sem_asb_t*
spf_sem_starten(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik, w32 mit_hauptmethode)
{
    semantik->sem_asb = spf_sem_asb(schöpfer->pspeicher, semantik->system, semantik->global);

    spf_sem_importe_registrieren(schöpfer, semantik);
    spf_sem_deklarationen_registrieren(schöpfer->pspeicher, semantik);
    spf_sem_symbole_analysieren(schöpfer->pspeicher, semantik, mit_hauptmethode);
    spf_sem_datentypen_abschließen(schöpfer->pspeicher, semantik);

    if (mit_hauptmethode)
    {
        if (semantik->hauptmethode == NULL)
        {
            spf_diagnostik_melden_fehler_hauptmethode_fehlt(schöpfer->pspeicher, semantik->diagnostik, bis_text(SSS_HAUPTMETHODE));
            return NULL;
        }

        spf_sem_globale_anweisungen_der_hauptmethode_zuordnen(schöpfer->pspeicher, semantik);
    }
    else
    {
        spf_sem_globale_anweisungen_analysieren(schöpfer->pspeicher, semantik);
    }

    return semantik->sem_asb;
}

void
spf_sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik)
{
    // @AUFGABE: zirkuläre importe verhindern
    g32 anzahl_anweisungen = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_anweisungen; ++i)
    {
        SPF_syn_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_IMPORT)
        {
            spf_sem_import_verarbeiten(schöpfer, semantik, anweisung->anweisung->import.dateiname);
        }

        else if (anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            SPF_syn_knoten_t* deklaration = anweisung->anweisung->deklaration.deklaration;
            if (deklaration->art != SPF_SYN_KNOTEN_DEKLARATION_IMPORT)
            {
                continue;
            }

            BIS_text_t dateiname = deklaration->deklaration->import.ausdruck->ausdruck->text.wert;
            BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->deklaration->namen, 0);
            BIS_datei_t datei;

            if (!schöpfer->bs.DateiEinlesen(dateiname, &datei))
            {
                // meldung erstatten
            }

            SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, dateiname, datei.inhalt);
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

            SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, dateiname, glieder);
            SPF_syn_asb_t asb = spf_syn_starten(syntax_neu, 0);

            SPF_sem_zone_t* global_neu = spf_sem_zone(schöpfer->pspeicher, name, semantik->system);
            SPF_semantik_t* semantik_neu = spf_semantik(schöpfer->pspeicher, &asb, semantik->system, global_neu);
            SPF_sem_asb_t* import_sem_asb = spf_sem_starten(schöpfer, semantik_neu, false);
            SPF_sem_symbol_t* symbol = spf_sem_symbol_zone(schöpfer->pspeicher, deklaration->spanne, SPF_SYM_MODUL, SPF_SYM_BEHANDELT, name, global_neu);
            deklaration->deklaration->symbol = symbol;

            if (!spf_sem_registrieren_symbol(schöpfer->pspeicher, semantik, semantik->zone, symbol->name, symbol))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(schöpfer->pspeicher, semantik->diagnostik, deklaration->spanne, name);
            }
        }
    }
}

void
spf_sem_deklarationen_registrieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 anweisung_idx = 0; anweisung_idx < anzahl_elemente; ++anweisung_idx)
    {
        Spf_Anweisung* knoten = bis_feld_zgr_element(semantik->syn_asb->anweisungen, anweisung_idx);
        if (knoten->art != SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SPF_syn_anweisung_t* anweisung = knoten->anweisung;
        Spf_Deklaration* dekl_knoten = anweisung->deklaration.deklaration;
        SPF_syn_deklaration_t* deklaration = dekl_knoten->deklaration;

        g32 anzahl_namen = bis_feld_anzahl(deklaration->namen);
        for (g32 namen_idx = 0; namen_idx < anzahl_namen; ++namen_idx)
        {
            BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->namen, namen_idx);
            switch (dekl_knoten->art)
            {
                case SPF_SYN_KNOTEN_DEKLARATION_IMPORT:
                {
                    // INFO: deklaration "import" wird bereits in der methode importe_registrieren behandelt.
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_VARIABLE:
                {
                    SPF_sem_symbol_t symbol = spf_sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SPF_SYM_VARIABLE, SPF_SYM_UNBEHANDELT,
                        name,
                        NULL);

                    deklaration->symbol = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);                    
                    if (!spf_symbol_gültig(deklaration->symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_ROUTINE:
                {
                    BIS_Feld(SPF_sem_datentyp_t) parameter = bis_feld_zgr(speicher, sizeof(SPF_sem_datentyp_t));
                    SPF_sem_datentyp_t* datentyp = spf_sem_datentyp_routine(speicher, parameter, NULL, dekl_knoten);
                    SPF_sem_symbol_t symbol = spf_sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SPF_SYM_ROUTINE, SPF_SYM_UNBEHANDELT,
                        name,
                        datentyp);

                    datentyp->symbol = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!datentyp->symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = datentyp->symbol;
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE:
                {
                    SPF_sem_datentyp_t* datentyp = spf_sem_datentyp_schablone(speicher, dekl_knoten);
                    SPF_sem_symbol_t symbol = spf_sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SPF_SYM_DATENTYP, SPF_SYM_BEHANDELT,
                        name,
                        datentyp);

                    datentyp->symbol = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!datentyp->symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = datentyp->symbol;

                    bis_feld_zgr_hinzufügen(speicher, &semantik->schablonen, dekl_knoten);
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_OPTION:
                {
                    SPF_sem_datentyp_t* datentyp = spf_sem_datentyp_option(speicher, NULL, dekl_knoten);
                    SPF_sem_symbol_t symbol = spf_sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SPF_SYM_DATENTYP, SPF_SYM_UNBEHANDELT,
                        name, datentyp);

                    datentyp->symbol = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    
                    if (!datentyp->symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = datentyp->symbol;
                } break;

                default:
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, dekl_knoten->spanne, dekl_knoten);
                    assert(!"unbekannte deklaration");
                } break;
            }
        }
    }
}

void
spf_sem_symbole_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, bool mit_hauptmethode)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_syn_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art != SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SPF_syn_knoten_t* deklaration = anweisung->anweisung->deklaration.deklaration;
        SPF_sem_symbol_t* symbol = deklaration->deklaration->symbol;

        if (mit_hauptmethode)
        {
            if (bis_text_ist_gleich(symbol->name, bis_text(SSS_HAUPTMETHODE)) &&
                symbol->art == SPF_SYM_ROUTINE)
            {
                semantik->hauptmethode = symbol;
            }
        }

        Spf_SemDeklaration* sem_deklaration = spf_sem_symbol_analysieren(speicher, semantik, symbol, deklaration);
        if (sem_deklaration != NULL)
        {
            Spf_SemAnweisung* sem_anweisung = spf_sem_anweisung_deklaration(speicher, anweisung, sem_deklaration);
            bis_feld_zgr_hinzufügen(speicher, &semantik->sem_asb->anweisungen, sem_anweisung);
        }
    }
}

Spf_SemDeklaration*
spf_sem_symbol_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration)
{
    if (symbol->status == SPF_SYM_BEHANDELT)
    {
        return NULL;
    }

    if (symbol->status == SPF_SYM_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, deklaration->spanne);
        return spf_sem_deklaration_ungültig(speicher, deklaration);
    }

    symbol->status = SPF_SYM_IN_BEHANDLUNG;
    Spf_SemDeklaration* erg = NULL;

    switch (deklaration->art)
    {
        case SPF_SYN_KNOTEN_DEKLARATION_VARIABLE:
        {
            erg = spf_sem_variable_analysieren(speicher, semantik, symbol, deklaration);
        } break;

        case SPF_SYN_KNOTEN_DEKLARATION_ROUTINE:
        {
            erg = spf_sem_routine_analysieren(speicher, semantik, symbol, deklaration);
        } break;

        case SPF_SYN_KNOTEN_DEKLARATION_OPTION:
        {
            erg = spf_sem_option_analysieren(speicher, semantik, symbol, deklaration);
        } break;

        case SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE:
        {
            erg = spf_sem_schablone_analysieren(speicher, semantik, symbol, deklaration, false);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, deklaration->spanne, deklaration);
        } break;
    }

    symbol->deklaration = erg;
    symbol->datentyp = erg->deklaration->datentyp;
    symbol->status = SPF_SYM_BEHANDELT;

    return erg;
}

void
spf_sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t*speicher, SPF_semantik_t* semantik)
{
    assert(semantik->hauptmethode);
    Spf_SemDeklaration* dekl = semantik->hauptmethode->deklaration;

    BIS_Feld(SPF_sem_anweisung_t) globale_anweisungen = bis_feld_zgr(speicher, sizeof(SPF_sem_anweisung_t));
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_syn_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION
        ||  anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_LADE
        ||  anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_IMPORT)
        {
            continue;
        }

        Spf_SemAnweisung* sem_anweisung = NULL;
        spf_sem_anweisung_analysieren(speicher, semantik, anweisung, NULL, &sem_anweisung);
        assert(sem_anweisung);

        bis_feld_zgr_hinzufügen(speicher, &globale_anweisungen, sem_anweisung);
    }

    Spf_SemAnweisung* globaler_block = spf_sem_anweisung_block(speicher, NULL, globale_anweisungen);
    // BIS_Feld(SPF_sem_anweisung_t*) block_anweisungen = bis_feld(sizeof(SPF_sem_anweisung_t*));
    // bis_feld_hinzufügen(&block_anweisungen, globaler_block);
    // SPF_sem_anweisung_t* neuer_rumpf = spf_sem_anweisung_block(speicher, NULL, block_anweisungen);

    // @AUFGABE: was passiert hier mit dem eignetlichen rumpf?
    dekl->deklaration->routine.rumpf = globaler_block;
}

void spf_sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_syn_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION
        ||  anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_LADE
        ||  anweisung->art == SPF_SYN_KNOTEN_ANWEISUNG_IMPORT)
        {
            continue;
        }

        Spf_SemAnweisung* sem_anweisung = NULL;
        spf_sem_anweisung_analysieren(speicher, semantik, anweisung, NULL, &sem_anweisung);
        assert(sem_anweisung);

        bis_feld_zgr_hinzufügen(speicher, &semantik->sem_asb->anweisungen, sem_anweisung);
    }
}

Spf_SemDeklaration*
spf_sem_variable_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration)
{
    SPF_sem_datentyp_t* datentyp = NULL;
    Spf_SemDeklaration* erg = NULL;
    Spf_SemAusdruck* initialisierung = NULL;

    if (Spezifizierung_Gültig(deklaration->deklaration->spezifizierung))
    {
        datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, deklaration->deklaration->spezifizierung);
        spf_sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
    }

    if (Ausdruck_Gültig(deklaration->deklaration->initialisierung))
    {
        initialisierung = spf_sem_ausdruck_analysieren(speicher, semantik, deklaration->deklaration->initialisierung, datentyp);

        if (datentyp == NULL)
        {
            datentyp = initialisierung->ausdruck->operand->datentyp;
        }
        else
        {
            if (!spf_sem_datentypen_kompatibel(datentyp, initialisierung->ausdruck->operand->datentyp, false))
            {
                SPF_spanne_t spanne = deklaration->deklaration->initialisierung->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher,
                    semantik->diagnostik,
                    spanne,
                    datentyp,
                    initialisierung->ausdruck->operand->datentyp);
            }
        }
    }

    if (datentyp == NULL)
    {
        spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, deklaration->spanne);
        return spf_sem_deklaration_ungültig(speicher, deklaration);
    }

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    erg = spf_sem_deklaration(speicher, deklaration, deklaration->art, symbole, datentyp, initialisierung);

    return erg;
}

Spf_SemDeklaration*
spf_sem_routine_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration)
{
    SPF_sem_datentyp_t* datentyp = symbol->datentyp;
    SPF_syn_knoten_t* routine = deklaration->deklaration->routine.ausdruck;
    BIS_feld_t parameter_liste = routine->ausdruck->routine.parameter;

    SPF_sem_zone_t* z = symbol->zone;
    z->über = semantik->zone;
    spf_sem_zone_betreten(speicher, semantik, symbol->zone);

    g32 anzahl_elemente = bis_feld_anzahl(parameter_liste);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_syn_knoten_t* parameter = bis_feld_zgr_element(parameter_liste, i);
        SPF_sem_datentyp_t* parameter_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, parameter->deklaration->spezifizierung);
        spf_sem_datentyp_abschließen(speicher, semantik, parameter_datentyp->symbol, parameter_datentyp, false);

        if (parameter_datentyp == NULL)
        {
            assert(!"meldung erstatten");
            return spf_sem_deklaration_ungültig(speicher, deklaration);
        }

        SPF_syn_knoten_t* initialisierung = parameter->deklaration->initialisierung;
        if (initialisierung->art != SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG)
        {
            Spf_SemAusdruck* parameter_op = spf_sem_ausdruck_analysieren(speicher, semantik, initialisierung, parameter_datentyp);
        }

        SPF_sem_symbol_t parameter_symbol = spf_sem_symbol_datentyp(
            speicher,
            parameter->spanne,
            SPF_SYM_VARIABLE,
            SPF_SYM_BEHANDELT,
            *(BIS_text_t*)bis_feld_zgr_element(parameter->deklaration->namen, 0),
            parameter_datentyp);

        if (!spf_sem_registrieren_symbol(speicher, semantik, symbol->zone, parameter_symbol.name, &parameter_symbol))
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, parameter->spanne, parameter_symbol.name);
            return NULL;
        }

        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.parameter, parameter_datentyp);
    }

    SPF_sem_datentyp_t* rückgabe = Datentyp_Nihil;
    if (routine->ausdruck->routine.rückgabe->art != SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
    {
        rückgabe = spf_sem_spezifizierung_analysieren(speicher, semantik, routine->ausdruck->routine.rückgabe);
    }

    datentyp->routine.rückgabe = rückgabe;

    // INFO: eine funktionsdeklaration kann ohne rumpf auskommen.
    Spf_SemAnweisung* rumpf = NULL;
    if (routine->ausdruck->routine.rumpf->art != SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG)
    {
        w32 erg = spf_sem_anweisung_analysieren(speicher, semantik, routine->ausdruck->routine.rumpf, datentyp->routine.rückgabe, &rumpf);
#if 0
            auto reduzierer = Reduzierer();
            rumpf = reduzierer.anweisung_transformieren(rumpf);
#endif

        if (!erg && rückgabe != Datentyp_Nihil)
        {
            spf_diagnostik_melden_fehler_rückgabe_fehlt(speicher, semantik->diagnostik, routine->ausdruck->routine.rückgabe->spanne);
        }
    }

    spf_sem_zone_verlassen(semantik);

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    Spf_SemDeklaration* erg = spf_sem_deklaration_routine(speicher, deklaration, symbole, datentyp, rumpf);

    return erg;
}

Spf_SemDeklaration*
spf_sem_option_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    Spf_Deklaration* deklaration)
{
    SPF_sem_datentyp_t* datentyp = symbol->datentyp;
    SPF_sem_zone_t* z = symbol->zone;

    z->über= semantik->zone;

    spf_sem_zone_betreten(speicher, semantik, symbol->zone);
    {
        SPF_syn_knoten_t* option = deklaration->deklaration->option.ausdruck;
        g32 anzahl_elemente = bis_feld_anzahl(option->ausdruck->option.eigenschaften);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            Spf_Deklaration* eigenschaft = bis_feld_zgr_element(option->ausdruck->option.eigenschaften, i);
            SPF_sem_datentyp_t* dt = NULL;
            if (eigenschaft->deklaration->spezifizierung)
            {
                dt = spf_sem_spezifizierung_analysieren(speicher, semantik, eigenschaft->deklaration->spezifizierung);
            }

            SPF_sem_operand_t* op = NULL;
            if (eigenschaft->deklaration->initialisierung)
            {
                Spf_SemAusdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, eigenschaft->deklaration->initialisierung, dt);
                op = ausdruck->ausdruck->operand;
            }

            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);
            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                spf_sem_datentyp_option_eigenschaft_hinzufügen(speicher, datentyp, dt, op, name);
                // datentyp->eigenschaft_hinzufügen(dt, op, name);
            }
        }
    }
    spf_sem_zone_verlassen(semantik);

    spf_sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    Spf_SemDeklaration* erg = spf_sem_deklaration_option(speicher, deklaration, symbole, datentyp);

    return erg;
}

Spf_SemDeklaration*
spf_sem_schablone_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration,
    w32 zirkularität_ignorieren)
{
    SPF_sem_datentyp_t* datentyp = symbol->datentyp;

    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT
    ||  datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG && zirkularität_ignorieren)
    {
        return NULL;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, deklaration->spanne);
        return NULL;
    }

    datentyp->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;
    assert(symbol != NULL);
    assert(datentyp != NULL);

    g64 größe = 0;
    g64 versatz = 0;

    SPF_sem_zone_t* z = symbol->zone;
    z->über = semantik->zone;

    spf_sem_zone_betreten(speicher, semantik, z);
    {
        g32 anzahl_elemente = bis_feld_anzahl(deklaration->deklaration->schablone.eigenschaften);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            SPF_syn_knoten_t* eigenschaft = bis_feld_zgr_element(deklaration->deklaration->schablone.eigenschaften, i);
            Spf_SemDeklaration* dt = spf_sem_deklaration_analysieren(speicher, semantik, eigenschaft);

            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);
            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                größe += dt->deklaration->datentyp->größe;

                if (!spf_sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, dt->deklaration->datentyp, versatz, name))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(speicher, semantik->diagnostik, deklaration->spanne, name);
                    return NULL;
                }
                versatz += dt->deklaration->datentyp->größe;
            }
        }
    }
    spf_sem_zone_verlassen(semantik);

    datentyp->größe = größe;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    Spf_SemDeklaration* erg = spf_sem_deklaration_schablone(speicher, deklaration, symbole, datentyp);

    return erg;
}

Spf_SemAusdruck*
spf_sem_muster_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_syn_knoten_t* muster,
    SPF_sem_datentyp_t* datentyp)
{
    switch (muster->art)
    {
        case SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = muster->ausdruck->bezeichner.wert;
            SPF_sem_symbol_t symbol = spf_sem_symbol_datentyp(speicher, muster->spanne, SPF_SYM_VARIABLE, SPF_SYM_BEHANDELT, name, datentyp);
            SPF_sem_symbol_t* symbol_zgr = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol.name, &symbol);
            if (!symbol_zgr)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, muster->spanne, name);
            }

            SPF_sem_operand_t* operand = spf_sem_operand_mit_symbol(speicher, symbol_zgr, SPF_SEM_OPERAND_MERKMAL_0);
            Spf_SemAusdruck* erg = spf_sem_ausdruck_bezeichner(speicher, muster, operand);

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            if (datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_kompositum_ohne_schablone(speicher, semantik->diagnostik, muster->spanne, datentyp, muster);
            }

            SPF_sem_datentyp_t* schablone = datentyp;
            SPF_syn_knoten_t* kompositum = muster;

            BIS_Feld(SPF_sem_eigenschaft_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_sem_eigenschaft_t));
            g32 anzahl_eigenschaften = bis_feld_anzahl(kompositum->ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SPF_syn_ausdruck_kompositum_eigenschaft_t* kompositum_eigenschaft = bis_feld_zgr_element(kompositum->ausdruck->kompositum.eigenschaften, i);
                w32 eigenschaft_gefunden = false;

                g32 schablone_anzahl_eigenschaften = bis_feld_anzahl(schablone->schablone.eigenschaften);
                for (g32 j = 0; j < schablone_anzahl_eigenschaften; ++j)
                {
                    SPF_sem_datentyp_schablone_eigenschaft_t* schablone_eigenschaft = bis_feld_zgr_element(schablone->schablone.eigenschaften, j);
                    if (bis_text_ist_gleich(kompositum_eigenschaft->name, schablone_eigenschaft->name) == 0)
                    {
                        SPF_sem_symbol_t symbol = spf_sem_symbol_datentyp(
                            speicher,
                            kompositum_eigenschaft->spanne,
                            SPF_SYM_VARIABLE,
                            SPF_SYM_BEHANDELT,
                            kompositum_eigenschaft->name,
                            schablone_eigenschaft->datentyp);

                        SPF_sem_symbol_t* symbol_zgr = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol.name, &symbol);
                        if (!symbol_zgr)
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, kompositum_eigenschaft->spanne, kompositum_eigenschaft->name);
                        }

                        Spf_SemAusdruck* kompositum_eigenschaft_ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, kompositum_eigenschaft->ausdruck, NULL);

                        if (spf_sem_datentypen_kompatibel(
                            schablone_eigenschaft->datentyp,
                            SynAusdr(kompositum_eigenschaft_ausdruck)->operand->datentyp, false) == SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL)
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                                speicher,
                                semantik->diagnostik,
                                kompositum_eigenschaft_ausdruck->spanne,
                                schablone_eigenschaft->datentyp, SynAusdr(kompositum_eigenschaft_ausdruck)->operand->datentyp);
                        }

                        eigenschaft_gefunden = true;
                        SynAusdr(kompositum_eigenschaft_ausdruck)->operand->symbol = symbol_zgr;
                        bis_feld_zgr_hinzufügen(speicher, &eigenschaften, spf_sem_eigenschaft(speicher, SynAusdr(kompositum_eigenschaft_ausdruck)->operand));

                        break;
                    }
                }

                if (!eigenschaft_gefunden)
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher,
                        semantik->diagnostik,
                        kompositum_eigenschaft->spanne,
                        datentyp->symbol,
                        kompositum_eigenschaft->name);
                }
            }

            Spf_SemAusdruck* erg = spf_sem_ausdruck_kompositum(
                speicher,
                muster,
                spf_sem_operand_mit_datentyp(speicher, datentyp, SPF_SEM_OPERAND_MERKMAL_0),
                eigenschaften);

            return erg;
        } break;

        default:
        {
            assert(!"unbekannter ausdruck");
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, muster->spanne, muster);
            return NULL;
        } break;
    }
}

Spf_SemDeklaration*
spf_sem_deklaration_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_syn_knoten_t* knoten)
{
    SPF_syn_deklaration_t* deklaration = knoten->deklaration;
    switch (knoten->art)
    {
        case SPF_SYN_KNOTEN_DEKLARATION_VARIABLE:
        {
            Spf_Spezifizierung* spezifizierung  = deklaration->spezifizierung;
            Spf_Ausdruck* syn_init = deklaration->initialisierung;

            SPF_sem_datentyp_t* dt_spez = NULL;
            if (spezifizierung)
            {
                dt_spez = spf_sem_spezifizierung_analysieren(speicher, semantik, spezifizierung);
                spf_sem_datentyp_abschließen(speicher, semantik, dt_spez->symbol, dt_spez, false);
            }

            SPF_sem_datentyp_t* dt_init = dt_spez;
            Spf_SemAusdruck* sem_init = NULL;
            if (syn_init)
            {
                sem_init = spf_sem_ausdruck_analysieren(speicher, semantik, syn_init, dt_spez);
                dt_init = sem_init->ausdruck->operand->datentyp;
                spf_sem_datentyp_abschließen(speicher, semantik, dt_init->symbol, dt_init, false);
            }

            if (dt_spez == NULL && dt_init != NULL)
            {
                dt_spez = dt_init;
            }

            if (!spf_sem_datentypen_kompatibel(dt_spez, dt_init, false))
            {
                SPF_spanne_t spanne = deklaration->initialisierung->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, dt_spez, dt_init);
            }

            SPF_sem_datentyp_t* datentyp = dt_spez
                    ? dt_spez
                    : dt_init;

            BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
            g32 anzahl_namen = bis_feld_anzahl(deklaration->namen);
            for (g32 i = 0; i < anzahl_namen; ++i)
            {
                BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->namen, i);
                SPF_sem_symbol_t sym = spf_sem_symbol_datentyp(
                    speicher,
                    knoten->spanne,
                    SPF_SYM_VARIABLE,
                    SPF_SYM_BEHANDELT,
                    name,
                    datentyp);

                SPF_sem_symbol_t* sym_zgr = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
                if (!sym_zgr)
                {
                    spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, name);
                }

                bis_feld_zgr_hinzufügen(speicher, &symbole, sym_zgr);
            }

            Spf_SemDeklaration* erg = spf_sem_deklaration(speicher, knoten, knoten->art, symbole, datentyp, NULL);

            return erg;
        } break;

        case SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE:
        {
            bis_feld_zgr_hinzufügen(speicher, &semantik->schablonen, deklaration);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, knoten->spanne, knoten);
            assert(!"unbekannte deklaration");
        } break;
    }

    return NULL;
}

SPF_sem_datentyp_t*
spf_sem_spezifizierung_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_syn_knoten_t* knoten)
{
    SPF_syn_spezifizierung_t* spezifizierung = knoten->spezifizierung;
    switch (knoten->art)
    {
        case SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            BIS_text_t name = spezifizierung->bezeichner.name;
            SPF_sem_symbol_t* symbol = spf_sem_bezeichner_analysieren(speicher, semantik, name);

            if (symbol == NULL)
            {
                spf_diagnostik_melden_fehler_unbekannter_datentyp(speicher, semantik->diagnostik, knoten->spanne, name);
                return spf_sem_datentyp_ungültig(speicher, spezifizierung);
            }

            return symbol->datentyp;
        } break;

        case SPF_SYN_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            SPF_syn_spezifizierung_t* feld = spezifizierung;

            SPF_sem_datentyp_t* basis_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, feld->feld.basis);
            Spf_SemAusdruck* index = NULL;
            SPF_sem_datentyp_t* index_datentyp = NULL;

            if (feld->feld.index)
            {
                index = spf_sem_ausdruck_analysieren(speicher, semantik, feld->feld.index, NULL);

                if (index != NULL && index->ausdruck->operand != NULL && index->ausdruck->operand->datentyp != NULL)
                {
                    index_datentyp = index->ausdruck->operand->datentyp;
                }
            }

            SPF_sem_datentyp_t* erg = spf_sem_datentyp_feld(speicher, basis_datentyp, index_datentyp);

            return erg;
        } break;

        case SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            SPF_sem_datentyp_t* basis_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->zeiger.basis);
            SPF_sem_datentyp_t* erg = spf_sem_datentyp_zeiger(speicher, basis_datentyp);
            return erg;
        } break;

        case SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            SPF_sem_datentyp_t* rückgabe = NULL;

            BIS_Feld(SPF_sem_datentyp_t) parameter = bis_feld_zgr(speicher, sizeof(SPF_sem_datentyp_t));
            g32 anzahl_parameter = bis_feld_anzahl(spezifizierung->routine.parameter);
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SPF_syn_knoten_t* param = bis_feld_zgr_element(spezifizierung->routine.parameter, i);
                SPF_sem_datentyp_t* param_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, param);

                if (param_datentyp == NULL)
                {
                    spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, knoten->spanne);
                    return NULL;
                }

                bis_feld_zgr_hinzufügen(speicher, &parameter, param_datentyp);
            }

            if (spezifizierung->routine.rückgabe)
            {
                rückgabe = spf_sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->routine.rückgabe);
            }

            SPF_sem_datentyp_t* erg = spf_sem_datentyp_routine(speicher, parameter, rückgabe, NULL);

            return erg;
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_spezifizierung(speicher, semantik->diagnostik, knoten->spanne, knoten);
            assert(!"unbekannte spezifizierung");
        } break;
    }

    assert(!"ungültigen datentyp zurückgeben?");
    return NULL;
}

SPF_sem_symbol_t*
spf_sem_bezeichner_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, BIS_text_t bezeichner)
{
    SPF_sem_symbol_t* erg = spf_sem_zone_symbol_suchen(semantik->zone, bezeichner, true);
    return erg;
}

void
spf_sem_datentypen_abschließen(BIS_speicher_t* speicher, SPF_semantik_t* semantik)
{
    for (g32 sym_idx = 0; sym_idx < bis_feld_anzahl(semantik->global->symbole); ++sym_idx)
    {
        SPF_sem_symbol_t* symbol = bis_feld_zgr_element(semantik->global->symbole, sym_idx);
        spf_sem_datentyp_abschließen(speicher, semantik, symbol, symbol->datentyp, false);
    }
}

void
spf_sem_datentyp_abschließen(
    BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_sem_datentyp_t* datentyp,
    w32 basis_eines_zeigers)
{
    if (datentyp->ist_abgeschlossen)
    {
        return;
    }

    switch (datentyp->art)
    {
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            spf_sem_schablone_analysieren(speicher, semantik, symbol, datentyp->deklaration, basis_eines_zeigers);
        } break;

        case SPF_DATENTYP_ART_FELD:
        {
            /*assert(!"Feld Datentyp abschließen");*/
        } break;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            SPF_sem_datentyp_t* basis = datentyp->zeiger.basis;
            spf_sem_datentyp_abschließen(speicher, semantik, basis->symbol, basis, true);
        } break;

        /*default: assert(!"implementieren"); break;*/
    }
}

Spf_SemAusdruck*
spf_sem_ausdruck_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_syn_knoten_t* knoten,
    SPF_sem_datentyp_t* erwarteter_datentyp)
{
    SPF_syn_ausdruck_t* ausdruck = knoten->ausdruck;
    switch (knoten->art)
    {
        case SPF_SYN_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            // auto *dez = ausdruck->als<Ausdruck_Dezimalzahl *>();
            SPF_sem_operand_t* op = spf_sem_operand_mit_datentyp(speicher, Datentyp_D32, SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH);
            op->wert = bis_wert_d32(speicher, ausdruck->dezimalzahl.wert);

            Spf_SemAusdruck* erg = spf_sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            SPF_sem_operand_t* op = spf_sem_operand_mit_datentyp(speicher, Datentyp_G32, SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH);
            op->wert = bis_wert_g32(speicher, ausdruck->ganzzahl.wert);

            Spf_SemAusdruck* erg = spf_sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_TEXT:
        {
            SPF_sem_operand_t* op = spf_sem_operand_mit_datentyp(speicher, Datentyp_Text, SPF_SEM_OPERAND_MERKMAL_LITERAL);
            op->wert = bis_wert_text(speicher, ausdruck->text.wert);

            Spf_SemAusdruck* erg = spf_sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            SPF_sem_symbol_t* symbol = spf_sem_bezeichner_analysieren(speicher, semantik, ausdruck->bezeichner.wert);
            if (!spf_symbol_gültig(symbol))
            {
                spf_diagnostik_melden_fehler_unbekannter_bezeichner(speicher, semantik->diagnostik, knoten->spanne, ausdruck->bezeichner.wert);

                Spf_SemAusdruck* erg = spf_sem_ausdruck(
                    speicher,
                    knoten,
                    SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG,
                    spf_sem_operand_ungültig(speicher)
                );

                return erg;
            }

            g32 merkmale = 0;
            if (symbol->datentyp && spf_sem_datentyp_ist_arithmetisch(symbol->datentyp))
            {
                merkmale = SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }

            Spf_SemAusdruck* erg = spf_sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                spf_sem_operand_mit_symbol(speicher, symbol, merkmale)
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_INDEX:
        {
            Spf_SemAusdruck* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.basis, NULL);
            if (basis == NULL)
            {
                return NULL;
            }

            Spf_SemAusdruck* index = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.index, NULL);
            if (index == NULL)
            {
                return NULL;
            }

            Spf_SemAusdruck* erg = spf_sem_ausdruck_index(
                speicher,
                knoten,
                index->ausdruck->operand,
                basis,
                index
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_UNÄR:
        {
            Spf_SemAusdruck* sem_ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->unär.ausdruck, NULL);

            Spf_SemAusdruck* erg = spf_sem_ausdruck_unär(
                speicher,
                knoten,
                sem_ausdruck->ausdruck->operand,
                ausdruck->unär.op,
                sem_ausdruck
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_BINÄR:
        {
            Spf_SemAusdruck* links  = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->binär.links, NULL);
            Spf_SemAusdruck* rechts = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->binär.rechts, NULL);

            if (ausdruck->binär.op >= SPF_SYN_AUSDRUCK_BINÄR_ADDITION && ausdruck->binär.op <= SPF_SYN_AUSDRUCK_BINÄR_MODULO
            ||  ausdruck->binär.op >= SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && ausdruck->binär.op <= SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS)
            {
                if (!spf_sem_datentyp_ist_arithmetisch(links->ausdruck->operand->datentyp))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(speicher, semantik->diagnostik, ausdruck->binär.links->spanne);
                    return NULL;
                }
                
                if (!spf_sem_datentyp_ist_arithmetisch(rechts->ausdruck->operand->datentyp))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(speicher, semantik->diagnostik, ausdruck->binär.rechts->spanne);
                    return NULL;
                }

                if (!spf_sem_datentypen_kompatibel(links->ausdruck->operand->datentyp, rechts->ausdruck->operand->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        links->ausdruck->operand->datentyp,
                        rechts->ausdruck->operand->datentyp);
                    return NULL;
                }

                Spf_SemAusdruck* erg = spf_sem_ausdruck_binär(
                    speicher,
                    knoten,
                    spf_sem_operand_mit_datentyp(speicher, links->ausdruck->operand->datentyp, SPF_SEM_OPERAND_MERKMAL_0),
                    ausdruck->binär.op,
                    links,
                    rechts
                );

                return erg;
            }
            else if (ausdruck->binär.op >= SPF_SYN_AUSDRUCK_BINÄR_GLEICH
            &&       ausdruck->binär.op <= SPF_SYN_AUSDRUCK_BINÄR_GRÖẞER_GLEICH)
            {
                if (!spf_sem_datentypen_kompatibel(
                    links->ausdruck->operand->datentyp,
                    rechts->ausdruck->operand->datentyp,
                    false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        links->ausdruck->operand->datentyp,
                        rechts->ausdruck->operand->datentyp);
                    return NULL;
                }

                Spf_SemAusdruck* erg = spf_sem_ausdruck_binär(
                    speicher,
                    knoten,
                    spf_sem_operand_mit_datentyp(speicher, Datentyp_Bool, SPF_SEM_OPERAND_MERKMAL_0),
                    ausdruck->binär.op,
                    links,
                    rechts
                );

                return erg;
            }
            else
            {
                assert(!"kein passender operand");
            }
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF:
        {
            Spf_SemAusdruck* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->aufruf.basis, NULL);
            if (basis == NULL)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            if (basis->ausdruck->operand->symbol->art != SPF_SYM_ROUTINE)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            SPF_sem_datentyp_t* routine_dt = basis->ausdruck->operand->datentyp;
            g32 anzahl_parameter = bis_feld_anzahl(routine_dt->routine.parameter);
            g32 anzahl_argumente = bis_feld_anzahl(ausdruck->aufruf.argumente);

            if (anzahl_parameter != anzahl_argumente)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            BIS_Feld(Spf_SemAusdruck) argumente = bis_feld_zgr(speicher, sizeof(Spf_SemAusdruck));
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SPF_sem_datentyp_t* parameter = bis_feld_zgr_element(routine_dt->routine.parameter, i);
                SPF_syn_knoten_t* argument = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
                Spf_SemAusdruck* sem_arg = spf_sem_ausdruck_analysieren(speicher, semantik, argument, parameter);

                if (!spf_sem_datentypen_kompatibel(
                    parameter,
                    sem_arg->ausdruck->operand->datentyp,
                    false))
                {
                    assert(!"meldung erstatten");
                    return NULL;
                }

                bis_feld_zgr_hinzufügen(speicher, &argumente, sem_arg);
            }

            Spf_SemAusdruck* erg = spf_sem_ausdruck_aufruf(
                speicher,
                knoten,
                spf_sem_operand_mit_datentyp(speicher, routine_dt->routine.rückgabe, SPF_SEM_OPERAND_MERKMAL_0),
                basis,
                argumente
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            Spf_SemAusdruck* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->eigenschaft.basis, NULL);
            if (basis == NULL)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            SPF_sem_operand_t* basis_op = basis->ausdruck->operand;
            SPF_sem_symbol_t* basis_sym = basis_op->symbol;
            Spf_Ausdruck* eigenschaft = ausdruck->eigenschaft.eigenschaft;

            if (basis_sym != NULL &&
                basis_sym->art == SPF_SYM_MODUL)
            {
                assert(eigenschaft->art == SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER);
                SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(
                    basis_sym->zone,
                    eigenschaft->ausdruck->bezeichner.wert,
                    true);

                Spf_SemAusdruck* erg = spf_sem_ausdruck_eigenschaft(
                    speicher,
                    knoten,
                    spf_sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0),
                    basis,
                    symbol
                );

                return erg;
            }
            else
            {
                if (basis_op->datentyp == NULL)
                {
                    assert(!"meldung erstatten");
                    return NULL;
                }

                spf_sem_datentyp_abschließen(speicher, semantik, basis_op->symbol, basis_op->datentyp, false);

                assert(eigenschaft->art == SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER);
                BIS_text_t name = eigenschaft->ausdruck->bezeichner.wert;
                SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(
                    basis_op->datentyp->symbol->zone,
                    name,
                    true);

                if (!spf_symbol_gültig(symbol))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher,
                        semantik->diagnostik,
                        eigenschaft->spanne,
                        basis_op->datentyp->symbol,
                        name);
                }

                Spf_SemAusdruck* erg = spf_sem_ausdruck_eigenschaft(
                    speicher,
                    knoten,
                    spf_sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0),
                    basis,
                    symbol);

                return erg;
            }
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            SPF_sem_datentyp_t* datentyp = NULL;
            if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung)
            &&  erwarteter_datentyp == NULL)
            {

                SPF_sem_symbol_t* symbol = speicher->Anfordern(speicher, sizeof(SPF_sem_symbol_t));
                *symbol = spf_sem_symbol_datentyp(
                    speicher,
                    knoten->spanne,
                    SPF_SYM_DATENTYP,
                    SPF_SYM_BEHANDELT,
                    bis_text("<anonymer datentyp>"),
                    NULL);

                datentyp = spf_sem_datentyp_schablone(speicher, NULL);
                datentyp->symbol = symbol;
                symbol->datentyp = datentyp;

                SPF_sem_zone_t* z = symbol->zone;
                z->über = semantik->zone;

                g64 versatz = 0;
                g64 größe = 0;

                spf_sem_zone_betreten(speicher, semantik, z);
                {
                    g32 anzahl_eigenschaften = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
                    for (g32 i = 0; i < anzahl_eigenschaften; ++i)
                    {
                        SPF_syn_ausdruck_kompositum_eigenschaft_t* eigenschaft = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);

                        Spf_SemAusdruck* op = spf_sem_ausdruck_analysieren(speicher, semantik, eigenschaft->ausdruck, NULL);
                        spf_sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, datentyp, versatz, eigenschaft->name);
                        SPF_sem_symbol_t eigenschaft_symbol = spf_sem_symbol_datentyp(
                            speicher,
                            eigenschaft->spanne,
                            SPF_SYM_VARIABLE,
                            SPF_SYM_BEHANDELT,
                            eigenschaft->name,
                            op->ausdruck->operand->datentyp);

                        if (!spf_sem_registrieren_symbol(speicher, semantik, z, eigenschaft_symbol.name, &eigenschaft_symbol))
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, eigenschaft->spanne, eigenschaft_symbol.name);
                        }

                        versatz += op->ausdruck->operand->datentyp->größe;
                        größe += op->ausdruck->operand->datentyp->größe;
                    }
                }
                spf_sem_zone_verlassen(semantik);

                datentyp->größe = größe;
                spf_sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
            }

            if (erwarteter_datentyp)
            {
                if (ausdruck->kompositum.spezifizierung)
                {
                    SPF_sem_datentyp_t* deklarierter_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, ausdruck->kompositum.spezifizierung);

                    if (deklarierter_datentyp == NULL)
                    {
                        assert(!"meldung erstatten");
                        return NULL;
                    }

                    spf_sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp->symbol, deklarierter_datentyp, false);

                    if (!spf_sem_datentypen_kompatibel(deklarierter_datentyp, erwarteter_datentyp, false))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher,
                            semantik->diagnostik,
                            knoten->spanne,
                            deklarierter_datentyp,
                            erwarteter_datentyp);
                        return NULL;
                    }
                }

                datentyp = erwarteter_datentyp;
            }
            else
            {
                SPF_sem_datentyp_t* deklarierter_datentyp = NULL;

                if (ausdruck->kompositum.spezifizierung)
                {
                    deklarierter_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, ausdruck->kompositum.spezifizierung);
                    spf_sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp->symbol, deklarierter_datentyp, false);
                }

                if (deklarierter_datentyp == NULL)
                {
#if 0
                    // INFO: anonymen datentyp erstellen
                    std::vector<Datentyp_Anon::Eigenschaft *> eigenschaften;
                    size_t versatz = 0;

                    for (auto eigenschaft : kompositum->eigenschaften())
                    {
                        if (!eigenschaft->ist_benamt())
                        {
                            assert(!"anonymer datentyp darf nur benamte eigenschaften enthalten.");
                        }

                        auto *eigenschaft_op = ausdruck_analysieren(eigenschaft->ausdruck());

                        if (eigenschaft_op->datentyp() == nullptr)
                        {
                            assert(!"datentyp konnte nicht hergeleitet werden.");
                        }

                        eigenschaften.push_back(new Datentyp_Anon::Eigenschaft(eigenschaft_op->datentyp(), versatz, eigenschaft->name()));
                        versatz += eigenschaft_op->datentyp()->größe();
                    }

                    datentyp = new Datentyp_Anon(eigenschaften);
#endif
                }
                else
                {
                    datentyp = deklarierter_datentyp;
                }
            }

            if (ausdruck->kompositum.ist_benamt && datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_benamte_eigenschaft(speicher, semantik->diagnostik, knoten->spanne);
                return NULL;
            }

            BIS_Feld(SPF_sem_eigenschaft_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_sem_eigenschaft_t));
            g32 anzahl_eigenschaften = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SPF_syn_ausdruck_kompositum_eigenschaft_t* eigenschaft = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
                if (ausdruck->kompositum.ist_benamt && !eigenschaft->ist_benamt)
                {
                    spf_diagnostik_melden_fehler_alle_benamt(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne);
                    return NULL;
                }

                spf_sem_datentyp_abschließen(speicher, semantik, datentyp->symbol, datentyp, false);

                if (eigenschaft->ist_benamt)
                {
                    w32 gefunden = false;

                    g32 schablone_anzahl_eigenschaften = bis_feld_anzahl(datentyp->schablone.eigenschaften);
                    for (g32 j = 0; j < schablone_anzahl_eigenschaften; ++j)
                    {
                        SPF_sem_datentyp_schablone_eigenschaft_t* schablone_eigenschaft = bis_feld_zgr_element(datentyp->schablone.eigenschaften, j);
                        if (bis_text_ist_gleich(schablone_eigenschaft->name, eigenschaft->name) == 0)
                        {
                            gefunden = true;
                            break;
                        }
                    }

                    // AUFGABE: mehrfache verwendung der selben eigenschaft prüfen

                    if (!gefunden)
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                            speicher,
                            semantik->diagnostik,
                            eigenschaft->ausdruck->spanne,
                            datentyp->symbol,
                            eigenschaft->name);
                        return NULL;
                    }

                    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(datentyp->symbol->zone, eigenschaft->name, false);
                    if (!spf_symbol_gültig(symbol))
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne, datentyp->symbol, eigenschaft->name);
                        return NULL;
                    }

                    SPF_sem_eigenschaft_t* sem_eigenschaft = spf_sem_eigenschaft(
                        speicher,
                        spf_sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0));
                    bis_feld_zgr_hinzufügen(speicher, &eigenschaften, sem_eigenschaft);
                }
            }

            Spf_SemAusdruck* erg = spf_sem_ausdruck_kompositum(
                speicher,
                knoten,
                spf_sem_operand_mit_datentyp(speicher, datentyp, SPF_SEM_OPERAND_MERKMAL_0),
                eigenschaften
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_REIHE:
        {
            Spf_SemAusdruck* min = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.min, NULL);
            Spf_SemAusdruck* max = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.max, NULL);
            Spf_SemAusdruck* erg = spf_sem_ausdruck_reihe(speicher,
                knoten,
                spf_sem_operand_mit_datentyp(speicher, Datentyp_N64, SPF_DATENTYP_MERKMAL_ARITHMETISCH),
                min, max);
            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;

        default:
        {
            assert(!"unbekannter ausdruck");
        } break;
    }

    return NULL;
}

w32
spf_sem_anweisung_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik,
    SPF_syn_knoten_t* knoten,
    SPF_sem_datentyp_t* ziel_typ,
    Spf_SemAnweisung** erg_param)
{
    assert(erg_param);
    w32 erg = false;
    SPF_syn_anweisung_t* anweisung = knoten->anweisung;

    switch (knoten->art)
    {
        case SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            Spf_SemAusdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->ausdruck.ausdruck, NULL);
            if (ausdruck != NULL)
            {
                *erg_param = spf_sem_anweisung_ausdruck(speicher, knoten, ausdruck);
            }
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_BLOCK:
        {
            BIS_Feld(Spf_SemAnweisung) block_anweisungen = bis_feld_zgr(speicher, sizeof(Spf_SemAnweisung));
            g32 anzahl_anweisungen = bis_feld_anzahl(anweisung->block.anweisungen);
            for (g32 i = 0; i < anzahl_anweisungen; ++i)
            {
                Spf_Anweisung* syn_anweisung = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                Spf_SemAnweisung* sem_anweisung = NULL;
                erg = spf_sem_anweisung_analysieren(speicher, semantik, syn_anweisung, ziel_typ, &sem_anweisung) || erg;
                assert(sem_anweisung);
                bis_feld_zgr_hinzufügen(speicher, &block_anweisungen, sem_anweisung);
            }

            *erg_param = spf_sem_anweisung_block(speicher, knoten, block_anweisungen);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            Spf_SemDeklaration* sem_deklaration = spf_sem_deklaration_analysieren(speicher, semantik, anweisung->deklaration.deklaration);
            *erg_param = spf_sem_anweisung_deklaration(speicher, knoten, sem_deklaration);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t weiter_markierung = spf_sem_markierung_erstellen(bis_text("weiter"));
            BIS_text_t raus_markierung = spf_sem_markierung_erstellen(bis_text("raus"));

            Spf_SemAusdruck* bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->solange.bedingung, Datentyp_Bool);

            SPF_sem_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
            Spf_SemAnweisung* rumpf = NULL;
            spf_sem_zone_betreten(speicher, semantik, solange_zone);
            {
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &global_markierungen, &paar);
                erg = spf_sem_anweisung_analysieren(speicher, semantik, anweisung->solange.rumpf, ziel_typ, &rumpf) && erg;
                bis_stapel_raus(&global_markierungen);
            }
            spf_sem_zone_verlassen(semantik);

            *erg_param = spf_sem_anweisung_solange(
                speicher,
                knoten,
                bedingung,
                rumpf,
                weiter_markierung,
                raus_markierung);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_FÜR:
        {
            SPF_sem_symbol_t* für_index_symbol = NULL;

            BIS_text_t weiter_markierung = spf_sem_markierung_erstellen(bis_text("weiter"));
            BIS_text_t raus_markierung = spf_sem_markierung_erstellen(bis_text("raus"));
            Spf_SemAusdruck* bedingung = NULL;
            Spf_SemAnweisung* für_rumpf = NULL;

            spf_sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("für"), semantik->zone));
            {
                if (anweisung->für.index != NULL)
                {
                    assert(anweisung->für.index->art == SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER);
                    BIS_text_t für_index_symbol_name = anweisung->für.index->ausdruck->bezeichner.wert;
                    SPF_sem_symbol_t für_index_sym = spf_sem_symbol_datentyp(
                        speicher,
                        anweisung->für.index->spanne,
                        SPF_SYM_VARIABLE,
                        SPF_SYM_BEHANDELT,
                        für_index_symbol_name,
                        NULL
                    );

                    für_index_symbol = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, für_index_symbol_name, &für_index_sym);
                    if (!für_index_symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, für_index_symbol_name);
                    }
                }
                else
                {
                    SPF_sem_symbol_t für_index_sym = spf_sem_symbol_datentyp(
                        speicher,
                        spf_spanne(),
                        SPF_SYM_VARIABLE,
                        SPF_SYM_BEHANDELT,
                        bis_text("it"),
                        NULL
                    );

                    für_index_symbol = spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, für_index_symbol->name, für_index_symbol);
                    if (!für_index_symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, bis_text("it"));
                    }
                }

                bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->für.bedingung, Datentyp_Bool);
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &global_markierungen, &paar);
                erg = spf_sem_anweisung_analysieren(speicher, semantik, anweisung->für.rumpf, ziel_typ, &für_rumpf) && erg;
                bis_stapel_raus(&global_markierungen);
            }
            spf_sem_zone_verlassen(semantik);

            *erg_param = spf_sem_anweisung_für(
                speicher,
                knoten,
                für_index_symbol,
                bedingung,
                für_rumpf,
                weiter_markierung,
                raus_markierung);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_WEITER:
        {
            if (global_markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne);
                return false;
            }

            BIS_paar_text_t markierungen = *(BIS_paar_text_t*) bis_stapel_raus(&global_markierungen);
            BIS_text_t weiter_markierung = markierungen.eins;

            *erg_param = spf_sem_anweisung_sprung(
                speicher,
                knoten,
                weiter_markierung);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_RAUS:
        {
            if (global_markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne);
                return false;
            }

            BIS_paar_text_t markierungen = *(BIS_paar_text_t*) bis_stapel_schauen(&global_markierungen);
            BIS_text_t raus_markierung = markierungen.zwei;

            *erg_param = spf_sem_anweisung_sprung(
                speicher,
                knoten,
                raus_markierung);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_RES:
        {
            if (ziel_typ == NULL)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne);
                return false;
            }

            Spf_SemAusdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->res.ausdruck, ziel_typ);

            if (!spf_sem_datentypen_kompatibel(ziel_typ, ausdruck->ausdruck->operand->datentyp, false))
            {
                SPF_spanne_t spanne = ausdruck->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, ziel_typ, ausdruck->ausdruck->operand->datentyp);
            }

            *erg_param = spf_sem_anweisung_res(
                speicher,
                knoten,
                ausdruck);

            erg = true;
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_WENN:
        {
            Spf_SemAusdruck* bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->wenn.bedingung, ziel_typ);
            if (bedingung->ausdruck->operand->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                assert(!"meldung erstatten");
            }

            Spf_SemAnweisung* rumpf = NULL;
            spf_sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text(""), semantik->zone));
            {
                erg = spf_sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.rumpf, ziel_typ, &rumpf);
            }
            spf_sem_zone_verlassen(semantik);

            Spf_SemAnweisung* sonst = NULL;
            if (anweisung->wenn.alternative)
            {
                erg = spf_sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.alternative, ziel_typ, &sonst) && erg;
            }

            *erg_param = spf_sem_anweisung_wenn(
                speicher,
                knoten,
                bedingung,
                rumpf,
                sonst);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_WEICHE:
        {
            Spf_SemAusdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->weiche.ausdruck, NULL);

            BIS_Feld(SPF_sem_muster_t) sem_muster = bis_feld_zgr(speicher, sizeof(SPF_sem_muster_t));
            g32 anzahl_muster = bis_feld_anzahl(anweisung->weiche.muster);
            for (g32 i = 0; i < anzahl_muster; ++i)
            {
                SPF_syn_muster_t* syn_muster = bis_feld_zgr_element(anweisung->weiche.muster, i);
                Spf_SemAusdruck* sem_ausdruck = NULL;
                Spf_SemAnweisung* rumpf = NULL;

                spf_sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("muster"), semantik->zone));
                {
                    sem_ausdruck = spf_sem_muster_analysieren(speicher, semantik, syn_muster->muster, ausdruck->ausdruck->operand->datentyp);
                    erg = spf_sem_anweisung_analysieren(speicher, semantik, syn_muster->anweisung, ziel_typ, &rumpf) && erg;
                }
                spf_sem_zone_verlassen(semantik);

                bis_feld_zgr_hinzufügen(speicher, &sem_muster, spf_sem_muster(speicher, syn_muster, sem_ausdruck, rumpf));
            }

            *erg_param = spf_sem_anweisung_weiche(
                speicher,
                knoten,
                ausdruck,
                sem_muster);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            Spf_SemAusdruck* links  = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->zuweisung.links, NULL);
            if (!sem_ausdruck_gültig(links))
            {
                SPF_spanne_t spanne = anweisung->zuweisung.links->spanne;
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(speicher, semantik->diagnostik, spanne, anweisung->zuweisung.links);
            }
            else
            {
                SPF_sem_datentyp_t* links_dt = links->ausdruck->operand->datentyp;
                spf_sem_datentyp_abschließen(speicher, semantik, links_dt->symbol, links_dt, false);
            }

            Spf_SemAusdruck* rechts = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->zuweisung.rechts, links->ausdruck->operand->datentyp);
            if (!sem_ausdruck_gültig(rechts))
            {
                SPF_spanne_t spanne = anweisung->zuweisung.rechts->spanne;
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(speicher, semantik->diagnostik, spanne, anweisung->zuweisung.rechts);
            }
            else
            {
                SPF_sem_datentyp_t* rechts_dt = rechts->ausdruck->operand->datentyp;
                spf_sem_datentyp_abschließen(speicher, semantik, rechts_dt->symbol, rechts_dt, false);
            }

            if (sem_ausdruck_gültig(links)
            &&  sem_ausdruck_gültig(rechts)
            &&  !spf_sem_datentypen_kompatibel(links->ausdruck->operand->datentyp, rechts->ausdruck->operand->datentyp, false))
            {
                SPF_spanne_t spanne = rechts->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher,
                    semantik->diagnostik,
                    spanne,
                    links->ausdruck->operand->datentyp,
                    rechts->ausdruck->operand->datentyp);
            }

            *erg_param = spf_sem_anweisung_zuweisung(
                speicher,
                knoten,
                anweisung->zuweisung.op,
                links,
                rechts);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_FINAL:
        {
            Spf_SemAnweisung* final_anweisung = NULL;
            spf_sem_anweisung_analysieren(speicher, semantik, anweisung->final.anweisung, ziel_typ, &final_anweisung);

            *erg_param = spf_sem_anweisung_final(
                speicher,
                knoten,
                final_anweisung);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_anweisung(speicher, semantik->diagnostik, knoten->spanne, knoten);
            assert(!"unbekannte anweisung");
        } break;
    }

    return erg;
}

void
spf_sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik, BIS_text_t dateiname)
{
    FILE *datei;
    char *inhalt = NULL;
    g64 größe = 0;

    BIS_speicher_t* speicher = schöpfer->pspeicher;

    if (fopen_s(&datei, dateiname.daten, "r") == 0)
    {
        fseek(datei, 0, SEEK_END);
        größe = ftell(datei);
        fseek(datei, 0, SEEK_SET);

        inhalt = speicher->Anfordern(speicher, größe + 1);
        if (inhalt)
        {
            fread(inhalt, 1, größe, datei);
            inhalt[größe] = '\0';
        }

        fclose(datei);
    }

    SPF_lexer_t* lexer = spf_lexer(speicher, dateiname, bis_text(inhalt));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

    SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, dateiname, glieder);
    SPF_syn_asb_t asb = spf_syn_starten(syntax_neu, 0);

    SPF_sem_zone_t* global_neu = spf_sem_zone(speicher, bis_text("import"), semantik->system);
    SPF_semantik_t* semantik_neu = spf_semantik(speicher, &asb, semantik->system, global_neu);
    SPF_sem_asb_t* sem_asb = spf_sem_starten(schöpfer, semantik_neu, false);

    g32 anzahl_symbole = bis_feld_anzahl(semantik_neu->global->symbole);
    for (g32 i = 0; i < anzahl_symbole; ++i)
    {
        SPF_sem_symbol_t* symbol = bis_feld_zgr_element(semantik_neu->global->symbole, i);
        if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol))
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, symbol->spanne, symbol->name);
        }
    }
}

SPF_sem_symbol_t*
spf_sem_registrieren_symbol(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_zone_t* zone, BIS_text_t name, SPF_sem_symbol_t* symbol)
{
    if (zone == NULL)
    {
        return spf_sem_symbol_ungültig(speicher, spf_spanne(), 0);
    }

    SPF_sem_symbol_t* erg = spf_sem_zone_symbol_registrieren(speicher, zone, name, symbol);
    return erg;
}

void
spf_sem_zone_betreten(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_zone_t* zone)
{
    // ACHTUNG: an dieser stelle geht uns die vorher aktive zone verloren,
    // wenn die übergebene zone ihren über nicht gesetzt hat.
    if (zone == NULL)
    {
        zone = spf_sem_zone(speicher, bis_text(""), NULL);
    }

    semantik->zone = zone;
}

void
spf_sem_zone_verlassen(SPF_semantik_t* semantik)
{
    semantik->zone = semantik->zone->über;
}

w32
spf_sem_operanden_kompatibel(SPF_sem_operand_t* ziel, SPF_sem_operand_t* quelle)
{
    return false;
}

void
spf_sem_system_zone_initialisieren(BIS_speicher_t* speicher, SPF_sem_zone_t* zone)
{
#define I(N, D, A, M, G) \
    { \
        Datentyp_##D = speicher->Anfordern(speicher, sizeof(SPF_sem_datentyp_t)); \
        *Datentyp_##D = (SPF_sem_datentyp_t){ .art = A, .merkmale = M, .größe = G, .ist_abgeschlossen = true }; \
        SPF_sem_symbol_t sym = spf_sem_symbol_datentyp(speicher, spf_spanne(), SPF_SYM_DATENTYP, SPF_SYM_BEHANDELT, bis_text(#N), Datentyp_##D); \
        SPF_sem_symbol_t* sym_##N = spf_sem_zone_symbol_registrieren(speicher, zone, bis_text(#N), &sym); \
        Datentyp_##D->symbol = sym_##N; \
    }

    I(n8,    N8,    SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 1);
    I(n16,   N16,   SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 2);
    I(n32,   N32,   SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 4);
    I(n64,   N64,   SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 8);
    I(n128,  N128,  SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 16);

    I(g8,    G8,    SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 1);
    I(g16,   G16,   SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 2);
    I(g32,   G32,   SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 4);
    I(g64,   G64,   SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 8);
    I(g128,  G128,  SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 16);

    I(d32,   D32,   SPF_DATENTYP_ART_DEZIMAL_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 4);
    I(d64,   D64,   SPF_DATENTYP_ART_DEZIMAL_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH, 8);

    I(text,  Text,  SPF_DATENTYP_ART_TEXT, SPF_DATENTYP_MERKMAL_0, 8);
    I(bool,  Bool,  SPF_DATENTYP_ART_BOOL, SPF_DATENTYP_MERKMAL_0, 4);
    I(nihil, Nihil, SPF_DATENTYP_ART_NIHIL, SPF_DATENTYP_MERKMAL_0, 4);
#undef I

    /* wahr */ {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_WAHR);
        SPF_sem_symbol_t sym = spf_sem_symbol_datentyp(speicher, spf_spanne(), SPF_SYM_KONSTANTE, SPF_SYM_BEHANDELT, text, Datentyp_Bool);
        Symbol_Wahr = spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    /* unwahr */ {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_UNWAHR);
        SPF_sem_symbol_t sym = spf_sem_symbol_datentyp(speicher, spf_spanne(), SPF_SYM_KONSTANTE, SPF_SYM_BEHANDELT, text, Datentyp_Bool);
        Symbol_Unwahr = spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }
}

BIS_text_t
spf_sem_markierung_erstellen(BIS_text_t markierung)
{
    char erg[1024];
    sprintf(erg, "%s_%d", markierung.daten, global_semantik_markierung_index++);

    return bis_text(erg);
}
