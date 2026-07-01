#include "spf/semantik.h"

#include "bis/feld.h"
#include "bis/paar.h"
#include "bis/stapel.h"
#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/diagnostik.h"
#include "spf/lexer.h"
#include "spf/operand.h"
#include "spf/schlüsserwörter.h"
#include "spf/sem_asb.h"
#include "spf/symbol.h"
#include "spf/syntax.h"
#include "spf/zone.h"

g32 global_semantik_markierung_index = 0;
// INFO: pair<weiter_markierung, raus_markierung>
BIS_stapel_t global_markierungen;

#define SSS_HAUPTMETHODE "Ausführen"

SEM_t*
sem_neu(BIS_speicher_t* speicher, SYN_asb_t* asb, SEM_zone_t* system, SEM_zone_t* global)
{
    SEM_t* erg = speicher->Anfordern(speicher, sizeof(SEM_t));
    sem_init(speicher, erg, asb, system, global);
    return erg;
}

void sem_init(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_asb_t*  asb,
    SEM_zone_t* system,
    SEM_zone_t* global)
{
    semantik->syn_asb = asb;
    semantik->system = system;
    semantik->global = global;
    semantik->zone = semantik->global;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->schablonen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    semantik->hauptmethode = NULL;
}

SEM_asb_t*
sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode)
{
    semantik->sem_asb = sem_asb(schöpfer->pspeicher, semantik->system, semantik->global);

    sem_importe_registrieren(schöpfer, semantik);
    sem_deklarationen_registrieren(schöpfer->pspeicher, semantik);
    sem_symbole_analysieren(schöpfer->pspeicher, semantik, mit_hauptmethode);
    sem_datentypen_abschließen(schöpfer->pspeicher, semantik);

    if (mit_hauptmethode)
    {
        if (semantik->hauptmethode == NULL)
        {
            spf_diagnostik_melden_fehler_hauptmethode_fehlt(schöpfer->pspeicher, semantik->diagnostik, bis_text(SSS_HAUPTMETHODE));
            return NULL;
        }

        sem_globale_anweisungen_der_hauptmethode_zuordnen(schöpfer->pspeicher, semantik);
    }
    else
    {
        sem_globale_anweisungen_analysieren(schöpfer->pspeicher, semantik);
    }

    return semantik->sem_asb;
}

void sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    // @AUFGABE: zirkuläre importe verhindern
    g32 anzahl_anweisungen = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_anweisungen; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            sem_import_verarbeiten(schöpfer, semantik, anweisung->anweisung->import.dateiname);
        }

        else if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            SYN_knoten_t* deklaration = anweisung->anweisung->deklaration.deklaration;
            if (deklaration->art != AST_KNOTEN_DEKLARATION_IMPORT)
            {
                continue;
            }

            BIS_text_t dateiname = SynAusdr(SynDekl(deklaration)->import.ausdruck)->import.dateiname;
            BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->deklaration->namen, 0);
            BIS_datei_t datei;

            if (!schöpfer->bs.DateiEinlesen(dateiname, &datei))
            {
                // meldung erstatten
            }

            SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, dateiname, datei.inhalt);
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

            SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, dateiname, glieder);
            SYN_asb_t asb = spf_syn_starten(syntax_neu, 0);

            SEM_zone_t* global_neu = spf_sem_zone(schöpfer->pspeicher, name, semantik->system);
            SEM_t* semantik_neu = sem_neu(schöpfer->pspeicher, &asb, semantik->system, global_neu);
            SEM_asb_t* import_sem_asb = sem_starten(schöpfer, semantik_neu, false);
            SEM_symbol_t* symbol = sem_symbol_zone(schöpfer->pspeicher, deklaration->spanne, SYM_MODUL, SYM_BEHANDELT, name, global_neu);
            deklaration->deklaration->symbol = symbol;

            if (!sem_registrieren_symbol(schöpfer->pspeicher, semantik, semantik->zone, symbol->name, symbol))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(schöpfer->pspeicher, semantik->diagnostik, deklaration->spanne, name);
            }
        }
    }
}

void sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 anweisung_idx = 0; anweisung_idx < anzahl_elemente; ++anweisung_idx)
    {
        Spf_Anweisung* knoten = bis_feld_zgr_element(semantik->syn_asb->anweisungen, anweisung_idx);
        if (knoten->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_anweisung_t* anweisung = knoten->anweisung;
        Syn_Deklaration* dekl_knoten = anweisung->deklaration.deklaration;
        SYN_deklaration_t* deklaration = dekl_knoten->deklaration;

        g32 anzahl_namen = bis_feld_anzahl(deklaration->namen);
        for (g32 namen_idx = 0; namen_idx < anzahl_namen; ++namen_idx)
        {
            BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->namen, namen_idx);
            switch (dekl_knoten->art)
            {
                case AST_KNOTEN_DEKLARATION_IMPORT:
                {
                    // INFO: deklaration "import" wird bereits in der methode importe_registrieren behandelt.
                }
                break;

                case AST_KNOTEN_DEKLARATION_VARIABLE:
                {
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SYM_VARIABLE, SYM_UNBEHANDELT,
                        name,
                        NULL);

                    deklaration->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!Symbol_Gültig(deklaration->symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }
                }
                break;

                case AST_KNOTEN_DEKLARATION_ROUTINE:
                {
                    BIS_Feld(SEM_datentyp_t) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t));
                    SEM_datentyp_t* datentyp = sem_datentyp_routine(speicher, parameter, NULL, dekl_knoten);
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SYM_ROUTINE, SYM_UNBEHANDELT,
                        name,
                        datentyp);

                    datentyp->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!datentyp->symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol   = datentyp->symbol;
                }
                break;

                case AST_KNOTEN_DEKLARATION_SCHABLONE:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp_schablone(speicher, dekl_knoten);
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SYM_DATENTYP, SYM_BEHANDELT,
                        name,
                        datentyp);

                    datentyp->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!datentyp->symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol   = datentyp->symbol;

                    bis_feld_zgr_hinzufügen(speicher, &semantik->schablonen, dekl_knoten);
                }
                break;

                case AST_KNOTEN_DEKLARATION_OPTION:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp_option(speicher, NULL, dekl_knoten);
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher,
                        dekl_knoten->spanne,
                        SYM_DATENTYP, SYM_UNBEHANDELT,
                        name, datentyp);

                    datentyp->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);

                    if (!datentyp->symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol   = datentyp->symbol;
                }
                break;

                default:
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, dekl_knoten->spanne, dekl_knoten);
                }
                break;
            }
        }
    }
}

void sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, bool mit_hauptmethode)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_knoten_t* knoten = anweisung->anweisung->deklaration.deklaration;
        SEM_symbol_t* symbol = knoten->deklaration->symbol;

        if (mit_hauptmethode)
        {
            if (bis_text_ist_gleich(symbol->name, bis_text(SSS_HAUPTMETHODE)) &&
                symbol->art == SYM_ROUTINE)
            {
                semantik->hauptmethode = symbol;
            }
        }

        Sem_Deklaration* deklaration = sem_symbol_analysieren(speicher, semantik, symbol, knoten);
        if (deklaration != NULL)
        {
            Sem_Anweisung* sem_anweisung = sem_anweisung_deklaration(speicher, anweisung, deklaration);
            bis_feld_zgr_hinzufügen(speicher, &semantik->sem_asb->anweisungen, sem_anweisung);
        }
    }
}

Sem_Deklaration*
sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik,
    SEM_symbol_t* symbol,
    SYN_knoten_t* deklaration)
{
    if (symbol->status == SYM_BEHANDELT)
    {
        return NULL;
    }

    if (symbol->status == SYM_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, deklaration->spanne);
        return sem_deklaration_ungültig(speicher, deklaration);
    }

    symbol->status = SYM_IN_BEHANDLUNG;
    Sem_Deklaration* erg = NULL;

    switch (deklaration->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            erg = sem_variable_analysieren(speicher, semantik, symbol, deklaration);
        }
        break;

        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            erg = sem_routine_analysieren(speicher, semantik, symbol, deklaration);
        }
        break;

        case AST_KNOTEN_DEKLARATION_OPTION:
        {
            erg = sem_option_analysieren(speicher, semantik, symbol, deklaration);
        }
        break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        {
            erg = sem_schablone_analysieren(speicher, semantik, symbol, deklaration, false);
        }
        break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, deklaration->spanne, deklaration);
        }
        break;
    }

    symbol->deklaration = erg;
    symbol->datentyp = erg->deklaration->datentyp;
    symbol->status = SYM_BEHANDELT;

    return erg;
}

void sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    Annahme(semantik->hauptmethode);
    Sem_Deklaration* dekl = semantik->hauptmethode->deklaration;

    BIS_Feld(SEM_anweisung_t*) anweisungen = bis_feld_zgr(speicher, sizeof(SEM_anweisung_t));
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION || anweisung->art == AST_KNOTEN_ANWEISUNG_LADE || anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            continue;
        }

        sem_anweisung_analysieren(speicher, semantik, anweisung, NULL, &anweisungen);
    }

    // bestehende anweisungen in der hauptmethode übernehmen
    for (g32 i = 0; i < bis_feld_anzahl(dekl->deklaration->routine.rumpf); ++i)
    {
        Sem_Anweisung* a = bis_feld_zgr_element(dekl->deklaration->routine.rumpf, i);
        bis_feld_zgr_hinzufügen(speicher, &anweisungen, a);
    }

    dekl->deklaration->routine.rumpf = anweisungen;
}

void sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->syn_asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_LADE
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            continue;
        }

        sem_anweisung_analysieren(speicher, semantik, anweisung, NULL, &semantik->sem_asb->anweisungen);
    }
}

Sem_Deklaration*
sem_variable_analysieren(BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SYN_knoten_t* deklaration)
{
    SEM_datentyp_t* datentyp = NULL;
    Sem_Deklaration* erg = NULL;
    Sem_Ausdruck* initialisierung = NULL;

    if (Spezifizierung_Gültig(SynDekl(deklaration)->spezifizierung))
    {
        datentyp = sem_spezifizierung_analysieren(speicher, semantik, deklaration->deklaration->spezifizierung);
        symbol->datentyp = datentyp;
        sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
    }

    if (Ausdruck_Gültig(deklaration->deklaration->initialisierung))
    {
        initialisierung = spf_sem_ausdruck_analysieren(speicher, semantik, deklaration->deklaration->initialisierung, datentyp);

        if (Datentyp_Gültig(datentyp))
        {
            datentyp = initialisierung->ausdruck->operand->datentyp;
        }
        else
        {
            if (!sem_datentypen_kompatibel(datentyp, initialisierung->ausdruck->operand->datentyp, false))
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

    if (Datentyp_Gültig(datentyp))
    {
        spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, deklaration->spanne);
        return sem_deklaration_ungültig(speicher, deklaration);
    }

    erg = sem_deklaration(speicher, deklaration, deklaration->art, symbol, datentyp, initialisierung);

    return erg;
}

Sem_Deklaration*
sem_routine_analysieren(BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SYN_knoten_t* deklaration)
{
    SEM_datentyp_t* datentyp = symbol->datentyp;
    SYN_knoten_t* routine = deklaration->deklaration->routine.ausdruck;
    BIS_feld_t parameter_liste = routine->ausdruck->routine.parameter;

    SEM_zone_t* z = symbol->zone;
    z->über = semantik->zone;
    sem_zone_betreten(speicher, semantik, symbol->zone);

    g32 anzahl_elemente = bis_feld_anzahl(parameter_liste);
    BIS_feld_t sem_parameter = bis_feld_zgr(speicher, sizeof(SEM_deklaration_t));
    BIS_Feld(SEM_symbol_t) parameter_symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t));
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* syn_parameter = bis_feld_zgr_element(parameter_liste, i);
        SEM_datentyp_t* parameter_datentyp = sem_spezifizierung_analysieren(speicher, semantik, syn_parameter->deklaration->spezifizierung);
        if (parameter_datentyp == NULL)
        {
            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, syn_parameter->spanne);
            return sem_deklaration_ungültig(speicher, deklaration);
        }

        if (parameter_datentyp->symbol != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, parameter_datentyp->symbol, parameter_datentyp, false);
        }

        SYN_knoten_t* syn_init     = syn_parameter->deklaration->initialisierung;
        Sem_Ausdruck* parameter_op = NULL;
        if (syn_init->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
        {
            parameter_op = spf_sem_ausdruck_analysieren(speicher, semantik, syn_init, parameter_datentyp);
        }

        SEM_symbol_t parameter_symbol = sem_symbol_datentyp(
            speicher,
            syn_parameter->spanne,
            SYM_VARIABLE,
            SYM_BEHANDELT,
            *(BIS_text_t*) bis_feld_zgr_element(syn_parameter->deklaration->namen, 0),
            parameter_datentyp);

        if (!sem_registrieren_symbol(speicher, semantik, symbol->zone, parameter_symbol.name, &parameter_symbol))
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, syn_parameter->spanne, parameter_symbol.name);
            return NULL;
        }

        SEM_symbol_t*    p_sym  = bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.parameter, parameter_datentyp);
        Sem_Deklaration* p_dekl = sem_deklaration(speicher, deklaration, deklaration->art, p_sym, datentyp, parameter_op);
        bis_feld_zgr_hinzufügen(speicher, &sem_parameter, p_dekl);
    }

    SEM_datentyp_t* rückgabe = Datentyp_Einheit;
    if (routine->ausdruck->routine.rückgabe->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG)
    {
        rückgabe = sem_spezifizierung_analysieren(speicher, semantik, routine->ausdruck->routine.rückgabe);
    }

    datentyp->routine.rückgabe = rückgabe;

    // INFO: eine funktionsdeklaration kann ohne rumpf auskommen.
    BIS_Feld(Sem_Anweisung*) rumpf = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));
    if (routine->ausdruck->routine.rumpf->art != AST_KNOTEN_ANWEISUNG_UNGÜLTIG)
    {
        w32 erg = sem_anweisung_analysieren(speicher, semantik, routine->ausdruck->routine.rumpf, datentyp->routine.rückgabe, &rumpf);

        if (!erg && rückgabe != Datentyp_Einheit)
        {
            spf_diagnostik_melden_fehler_rückgabe_fehlt(speicher, semantik->diagnostik, routine->ausdruck->routine.rückgabe->spanne);
        }
    }

    sem_zone_verlassen(semantik);
    Sem_Deklaration* erg = sem_deklaration_routine(speicher, deklaration, symbol, datentyp, rumpf, sem_parameter, rückgabe);

    return erg;
}

Sem_Deklaration*
sem_option_analysieren(BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Spf_Deklaration* deklaration)
{
    SEM_datentyp_t* datentyp = symbol->datentyp;
    SEM_zone_t* z = symbol->zone;
    z->über = semantik->zone;

    sem_zone_betreten(speicher, semantik, symbol->zone);
    {
        SYN_knoten_t* option = deklaration->deklaration->option.ausdruck;
        g32 anzahl_elemente = bis_feld_anzahl(option->ausdruck->option.eigenschaften);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            Spf_Deklaration* eigenschaft = bis_feld_zgr_element(option->ausdruck->option.eigenschaften, i);

            // @INFO: standardmäßig den datentyp auf g32 setzen. falls der datentyp
            // explizit durch benutzer gesetzt wurde, wird der datentyp entsprechend
            // überschrieben.
            SEM_datentyp_t* dt = Datentyp_G32;
            if (eigenschaft->deklaration->spezifizierung)
            {
                dt = sem_spezifizierung_analysieren(speicher, semantik, eigenschaft->deklaration->spezifizierung);
            }

            SEM_operand_t* op = NULL;
            if (eigenschaft->deklaration->initialisierung)
            {
                Sem_Ausdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, eigenschaft->deklaration->initialisierung, dt);
                op = ausdruck->ausdruck->operand;
            }

            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);
            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                sem_datentyp_option_eigenschaft_hinzufügen(speicher, datentyp, dt, op, name);
            }
        }
    }
    sem_zone_verlassen(semantik);

    sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
    Sem_Deklaration* erg = sem_deklaration_option(speicher, deklaration, symbol, datentyp);

    return erg;
}

Sem_Deklaration*
sem_schablone_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SYN_knoten_t* deklaration,
    w32 zirkularität_ignorieren)
{
    SEM_datentyp_t* datentyp = symbol->datentyp;

    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT || datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG && zirkularität_ignorieren)
    {
        return NULL;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, deklaration->spanne);
        return NULL;
    }

    datentyp->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;
    Annahme(symbol != NULL);
    Annahme(datentyp != NULL);

    g64 größe = 0;
    g64 versatz = 0;

    SEM_zone_t* z = symbol->zone;
    z->über = semantik->zone;

    sem_zone_betreten(speicher, semantik, z);
    {
        g32 anzahl_elemente = bis_feld_anzahl(deklaration->deklaration->schablone.eigenschaften);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            SYN_knoten_t* eigenschaft  = bis_feld_zgr_element(deklaration->deklaration->schablone.eigenschaften, i);
            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);

            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                Sem_Deklaration* dt = sem_deklaration_analysieren(speicher, semantik, name, eigenschaft);
                größe += dt->deklaration->datentyp->größe;

                if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, datentyp, dt->deklaration->datentyp, versatz, name))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(speicher, semantik->diagnostik, deklaration->spanne, name);
                    return NULL;
                }
                versatz += dt->deklaration->datentyp->größe;
            }
        }
    }
    sem_zone_verlassen(semantik);

    datentyp->größe = größe;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    Sem_Deklaration* erg = sem_deklaration_schablone(speicher, deklaration, symbol, datentyp);

    return erg;
}

Sem_Ausdruck*
sem_muster_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* muster,
    SEM_datentyp_t* datentyp)
{
    switch (muster->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = muster->ausdruck->bezeichner.wert;
            SEM_symbol_t symbol = sem_symbol_datentyp(speicher, muster->spanne, SYM_VARIABLE, SYM_BEHANDELT, name, datentyp);
            SEM_symbol_t* symbol_zgr = sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol.name, &symbol);
            if (!symbol_zgr)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, muster->spanne, name);
            }

            SEM_operand_t* operand = sem_operand_mit_symbol(speicher, symbol_zgr, SPF_SEM_OPERAND_MERKMAL_0);
            Sem_Ausdruck* erg = sem_ausdruck_bezeichner(speicher, muster, operand);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            if (datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_kompositum_ohne_schablone(speicher, semantik->diagnostik, muster->spanne, datentyp, muster);
            }

            SEM_datentyp_t* schablone = datentyp;
            SYN_knoten_t* kompositum = muster;

            BIS_Feld(SEM_eigenschaft_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SEM_eigenschaft_t));
            g32 anzahl_eigenschaften = bis_feld_anzahl(kompositum->ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* kompositum_eigenschaft = bis_feld_zgr_element(kompositum->ausdruck->kompositum.eigenschaften, i);
                w32 eigenschaft_gefunden = false;

                g32 schablone_anzahl_eigenschaften = bis_feld_anzahl(schablone->schablone.eigenschaften);
                for (g32 j = 0; j < schablone_anzahl_eigenschaften; ++j)
                {
                    SEM_datentyp_schablone_eigenschaft_t* schablone_eigenschaft = bis_feld_zgr_element(schablone->schablone.eigenschaften, j);
                    if (bis_text_ist_gleich(kompositum_eigenschaft->name, schablone_eigenschaft->name) == 0)
                    {
                        SEM_symbol_t symbol = sem_symbol_datentyp(
                            speicher,
                            kompositum_eigenschaft->spanne,
                            SYM_VARIABLE,
                            SYM_BEHANDELT,
                            kompositum_eigenschaft->name,
                            schablone_eigenschaft->datentyp);

                        SEM_symbol_t* symbol_zgr = sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol.name, &symbol);
                        if (!symbol_zgr)
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, kompositum_eigenschaft->spanne, kompositum_eigenschaft->name);
                        }

                        Sem_Ausdruck* kompositum_eigenschaft_ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, kompositum_eigenschaft->ausdruck, NULL);

                        if (sem_datentypen_kompatibel(
                                schablone_eigenschaft->datentyp,
                                SynAusdr(kompositum_eigenschaft_ausdruck)->operand->datentyp, false) == SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL)
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                                speicher,
                                semantik->diagnostik,
                                kompositum_eigenschaft_ausdruck->spanne,
                                schablone_eigenschaft->datentyp, SynAusdr(kompositum_eigenschaft_ausdruck)->operand->datentyp);
                        }

                        eigenschaft_gefunden                                       = true;
                        SynAusdr(kompositum_eigenschaft_ausdruck)->operand->symbol = symbol_zgr;
                        bis_feld_zgr_hinzufügen(speicher, &eigenschaften, sem_eigenschaft(speicher, SynAusdr(kompositum_eigenschaft_ausdruck)->operand));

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

            Sem_Ausdruck* erg = sem_ausdruck_kompositum(
                speicher,
                muster,
                sem_operand_mit_datentyp(speicher, datentyp, SPF_SEM_OPERAND_MERKMAL_0),
                eigenschaften);

            return erg;
        }
        break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, muster->spanne, muster);
            return NULL;
        }
        break;
    }
}

Sem_Deklaration*
sem_deklaration_analysieren(BIS_speicher_t* speicher,
    SEM_t*                                  semantik,
    BIS_text_t                              name,
    SYN_knoten_t*                           knoten)
{
    SYN_deklaration_t* deklaration = knoten->deklaration;
    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            Spf_Spezifizierung* spezifizierung = deklaration->spezifizierung;
            Spf_Ausdruck*       syn_init       = deklaration->initialisierung;

            SEM_datentyp_t*     dt_spez        = NULL;
            if (spezifizierung)
            {
                dt_spez = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung);
                if (dt_spez != NULL && dt_spez->symbol != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, dt_spez->symbol, dt_spez, false);
                }
            }

            SEM_datentyp_t* dt_init  = dt_spez;
            Sem_Ausdruck*   sem_init = NULL;
            if (syn_init)
            {
                sem_init = spf_sem_ausdruck_analysieren(speicher, semantik, syn_init, dt_spez);
                if (sem_ausdruck_gültig(sem_init) && sem_init->ausdruck->operand != NULL && sem_init->ausdruck->operand->datentyp != NULL)
                {
                    dt_init = sem_init->ausdruck->operand->datentyp;
                    if (dt_init->symbol != NULL)
                    {
                        sem_datentyp_abschließen(speicher, semantik, dt_init->symbol, dt_init, false);
                    }
                }
            }

            if (dt_spez == NULL && dt_init != NULL)
            {
                dt_spez = dt_init;
            }

            if (dt_spez != NULL && dt_init != NULL && !sem_datentypen_kompatibel(dt_spez, dt_init, false))
            {
                SPF_spanne_t spanne = deklaration->initialisierung->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, dt_spez, dt_init);
            }

            SEM_datentyp_t* datentyp = dt_spez ? dt_spez : dt_init;

            SEM_symbol_t sym = sem_symbol_datentyp(
                speicher,
                knoten->spanne,
                SYM_VARIABLE,
                SYM_BEHANDELT,
                name,
                datentyp);

            SEM_symbol_t* sym_zgr = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
            if (!sym_zgr)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, name);
            }

            Sem_Deklaration* erg = sem_deklaration(speicher, knoten, knoten->art, sym_zgr, datentyp, NULL);

            return erg;
        }
        break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        {
            bis_feld_zgr_hinzufügen(speicher, &semantik->schablonen, deklaration);
        }
        break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, knoten->spanne, knoten);
        }
        break;
    }

    return NULL;
}

SEM_datentyp_t*
sem_spezifizierung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;
    switch (knoten->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            BIS_text_t    name   = spezifizierung->bezeichner.name;
            SEM_symbol_t* symbol = sem_bezeichner_analysieren(speicher, semantik, name);

            if (symbol == NULL)
            {
                spf_diagnostik_melden_fehler_unbekannter_datentyp(speicher, semantik->diagnostik, knoten->spanne, name);
                return sem_datentyp_ungültig(speicher, spezifizierung);
            }

            return symbol->datentyp;
        }
        break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            SYN_spezifizierung_t* feld           = spezifizierung;

            SEM_datentyp_t*       basis_datentyp = sem_spezifizierung_analysieren(speicher, semantik, feld->feld.basis);
            Sem_Ausdruck*         index          = NULL;
            SEM_datentyp_t*       index_datentyp = NULL;

            if (feld->feld.index)
            {
                index = spf_sem_ausdruck_analysieren(speicher, semantik, feld->feld.index, NULL);

                if (index != NULL && index->ausdruck->operand != NULL && index->ausdruck->operand->datentyp != NULL)
                {
                    index_datentyp = index->ausdruck->operand->datentyp;
                }
            }

            SEM_datentyp_t* erg = sem_datentyp_feld(speicher, basis_datentyp, index_datentyp);

            return erg;
        }
        break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            SEM_datentyp_t* basis_datentyp = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->zeiger.basis);
            SEM_datentyp_t* erg            = sem_datentyp_zeiger(speicher, basis_datentyp);
            return erg;
        }
        break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            SEM_datentyp_t* rückgabe           = NULL;

            BIS_Feld(SEM_datentyp_t) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t));
            g32 anzahl_parameter               = bis_feld_anzahl(spezifizierung->routine.parameter);
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SYN_knoten_t*   param          = bis_feld_zgr_element(spezifizierung->routine.parameter, i);
                SEM_datentyp_t* param_datentyp = sem_spezifizierung_analysieren(speicher, semantik, param);

                if (param_datentyp == NULL)
                {
                    spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, knoten->spanne);
                    return NULL;
                }

                bis_feld_zgr_hinzufügen(speicher, &parameter, param_datentyp);
            }

            if (spezifizierung->routine.rückgabe)
            {
                rückgabe = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->routine.rückgabe);
            }

            SEM_datentyp_t* erg = sem_datentyp_routine(speicher, parameter, rückgabe, NULL);

            return erg;
        }
        break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_spezifizierung(speicher, semantik->diagnostik, knoten->spanne, knoten);
        }
        break;
    }

    return NULL;
}

SEM_symbol_t*
sem_bezeichner_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t bezeichner)
{
    SEM_symbol_t* erg = spf_sem_zone_symbol_suchen(semantik->zone, bezeichner, true);
    return erg;
}

void sem_datentypen_abschließen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    for (g32 sym_idx = 0; sym_idx < bis_feld_anzahl(semantik->global->symbole); ++sym_idx)
    {
        SEM_symbol_t* symbol = bis_feld_zgr_element(semantik->global->symbole, sym_idx);
        sem_datentyp_abschließen(speicher, semantik, symbol, symbol->datentyp, false);
    }
}

void sem_datentyp_abschließen(
    BIS_speicher_t* speicher,
    SEM_t*          semantik,
    SEM_symbol_t*   symbol,
    SEM_datentyp_t* datentyp,
    w32             basis_eines_zeigers)
{
    if (symbol && symbol->art == SYM_MODUL)
    {
        return;
    }

    if (datentyp->ist_abgeschlossen)
    {
        return;
    }

    switch (datentyp->art)
    {
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            sem_schablone_analysieren(speicher, semantik, symbol, datentyp->deklaration, basis_eines_zeigers);
        }
        break;

        case SPF_DATENTYP_ART_FELD:
        {
            /*assert(!"Feld Datentyp abschließen");*/
        }
        break;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            SEM_datentyp_t* basis = datentyp->zeiger.basis;
            sem_datentyp_abschließen(speicher, semantik, basis->symbol, basis, true);
        }
        break;

            /*default: assert(!"implementieren"); break;*/
    }
}

/* ausdruck analysieren {{{ */
Sem_Ausdruck*
spf_sem_ausdruck_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            SEM_operand_t* op = sem_operand_mit_datentyp(speicher, Datentyp_D32, SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH);
            op->wert = bis_wert_d32(speicher, ausdruck->dezimalzahl.wert);

            knoten->datentyp = op->datentyp;
            knoten->symbol = op->symbol;
            knoten->wert = op->wert;

            Sem_Ausdruck* erg     = sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            SEM_operand_t* op = sem_operand_mit_datentyp(speicher, Datentyp_G32, SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH);
            op->wert = bis_wert_g32(speicher, ausdruck->ganzzahl.wert);

            knoten->datentyp = op->datentyp;
            knoten->symbol = op->symbol;
            knoten->wert = op->wert;

            Sem_Ausdruck* erg     = sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            SEM_operand_t* op = sem_operand_mit_datentyp(speicher, Datentyp_Text, SPF_SEM_OPERAND_MERKMAL_LITERAL);
            op->wert = bis_wert_text(speicher, ausdruck->text.wert);

            knoten->datentyp = op->datentyp;
            knoten->symbol = op->symbol;
            knoten->wert = op->wert;

            Sem_Ausdruck* erg     = sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            SEM_symbol_t* symbol = sem_bezeichner_analysieren(speicher, semantik, ausdruck->bezeichner.wert);
            if (!Symbol_Gültig(symbol))
            {
                spf_diagnostik_melden_fehler_unbekannter_bezeichner(speicher, semantik->diagnostik, knoten->spanne, ausdruck->bezeichner.wert);

                Sem_Ausdruck* erg = sem_ausdruck(
                    speicher,
                    knoten,
                    AST_KNOTEN_AUSDRUCK_UNGÜLTIG,
                    sem_operand_ungültig(speicher));

                return erg;
            }

            g32 merkmale = 0;
            if (symbol->datentyp && sem_datentyp_ist_arithmetisch(symbol->datentyp))
            {
                merkmale = SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }

            SEM_operand_t* op = sem_operand_mit_symbol(speicher, symbol, merkmale);

            knoten->datentyp = op->datentyp;
            knoten->symbol = op->symbol;
            knoten->wert = op->wert;

            Sem_Ausdruck* erg = sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                op);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            Sem_Ausdruck* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.basis, NULL);
            if (basis == NULL)
            {
                return NULL;
            }

            Sem_Ausdruck* index = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.index, NULL);
            if (index == NULL)
            {
                return NULL;
            }

            Sem_Ausdruck* erg = sem_ausdruck_index(
                speicher,
                knoten,
                index->ausdruck->operand,
                basis,
                index);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            Sem_Ausdruck* sem_ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->unär.ausdruck, NULL);
            if (!sem_ausdruck_gültig(sem_ausdruck))
            {
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            Sem_Ausdruck* erg = sem_ausdruck_unär(
                speicher,
                knoten,
                sem_ausdruck->ausdruck->operand,
                ausdruck->unär.op,
                sem_ausdruck);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            Sem_Ausdruck* links  = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->binär.links, NULL);
            Sem_Ausdruck* rechts = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->binär.rechts, NULL);

            if (!sem_ausdruck_gültig(links) || !sem_ausdruck_gültig(rechts))
            {
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            SEM_datentyp_t* links_dt  = links->ausdruck->operand->datentyp;
            SEM_datentyp_t* rechts_dt = rechts->ausdruck->operand->datentyp;

            if (links_dt == NULL || rechts_dt == NULL)
            {
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            if (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_ADDITION && ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_MODULO || ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS)
            {
                if (!sem_datentyp_ist_arithmetisch(links_dt))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                        speicher,
                        semantik->diagnostik,
                        ausdruck->binär.links->spanne);

                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                if (!sem_datentyp_ist_arithmetisch(rechts_dt))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(speicher, semantik->diagnostik, ausdruck->binär.rechts->spanne);
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                if (!sem_datentypen_kompatibel(links_dt, rechts_dt, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        links_dt,
                        rechts_dt);
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                Sem_Ausdruck* erg = sem_ausdruck_binär(
                    speicher,
                    knoten,
                    sem_operand_mit_datentyp(speicher, links_dt, SPF_SEM_OPERAND_MERKMAL_0),
                    ausdruck->binär.op,
                    links,
                    rechts);

                return erg;
            }
            else if (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_GLEICH
            &&       ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH)
            {
                if (!sem_datentypen_kompatibel(
                        links_dt,
                        rechts_dt,
                        false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        links_dt,
                        rechts_dt);
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                Sem_Ausdruck* erg = sem_ausdruck_binär(
                    speicher,
                    knoten,
                    sem_operand_mit_datentyp(speicher, Datentyp_Bool, SPF_SEM_OPERAND_MERKMAL_0),
                    ausdruck->binär.op,
                    links,
                    rechts);

                return erg;
            }
            else
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return sem_ausdruck_ungültig(speicher, knoten);
            }
        }
        break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            Sem_Ausdruck* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->aufruf.basis, NULL);
            if (!sem_ausdruck_gültig(basis))
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            SEM_operand_t* basis_op = basis->ausdruck->operand;
            if (basis_op == NULL || basis_op->symbol == NULL)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            if (basis_op->symbol->art != SYM_ROUTINE)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            SEM_datentyp_t* routine_dt = basis_op->datentyp;
            if (routine_dt == NULL)
            {
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            g32 anzahl_parameter = bis_feld_anzahl(routine_dt->routine.parameter);
            g32 anzahl_argumente = bis_feld_anzahl(ausdruck->aufruf.argumente);

            if (anzahl_parameter != anzahl_argumente)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            BIS_Feld(Sem_Ausdruck) argumente = bis_feld_zgr(speicher, sizeof(Sem_Ausdruck));
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SEM_datentyp_t* parameter = bis_feld_zgr_element(routine_dt->routine.parameter, i);
                SYN_knoten_t*   argument  = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
                Sem_Ausdruck*   sem_arg   = spf_sem_ausdruck_analysieren(speicher, semantik, argument, parameter);

                if (!sem_ausdruck_gültig(sem_arg))
                {
                    continue;
                }

                if (!sem_datentypen_kompatibel(
                        parameter,
                        sem_arg->ausdruck->operand->datentyp,
                        false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        argument->spanne,
                        parameter,
                        sem_arg->ausdruck->operand->datentyp);
                    continue;
                }

                bis_feld_zgr_hinzufügen(speicher, &argumente, sem_arg);
            }

            SEM_datentyp_t* rückgabe = routine_dt->routine.rückgabe;
            if (rückgabe == NULL)
            {
                rückgabe = Datentyp_Einheit;
            }

            Sem_Ausdruck* erg = sem_ausdruck_aufruf(
                speicher,
                knoten,
                sem_operand_mit_datentyp(speicher, rückgabe, SPF_SEM_OPERAND_MERKMAL_0),
                basis,
                argumente);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            Sem_Ausdruck* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->eigenschaft.basis, NULL);
            if (!sem_ausdruck_gültig(basis))
            {
                return sem_ausdruck_ungültig(speicher, knoten);
            }

            SEM_operand_t* basis_op    = basis->ausdruck->operand;
            SEM_symbol_t*      basis_sym   = basis_op->symbol;
            Spf_Ausdruck*      eigenschaft = ausdruck->eigenschaft.eigenschaft;

            if (basis_sym != NULL
            &&  basis_sym->art == SYM_MODUL)
            {
                if (eigenschaft->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                {
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(
                    basis_sym->zone,
                    eigenschaft->ausdruck->bezeichner.wert,
                    true);

                Sem_Ausdruck* erg = sem_ausdruck_eigenschaft(
                    speicher,
                    knoten,
                    sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0),
                    basis,
                    symbol);

                return erg;
            }
            else
            {
                if (basis_op->datentyp == NULL)
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        NULL,
                        bis_text("eigenschaft"));
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                sem_datentyp_abschließen(speicher, semantik, basis_op->symbol, basis_op->datentyp, false);

                if (eigenschaft->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                {
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                BIS_text_t    name   = eigenschaft->ausdruck->bezeichner.wert;
                SEM_datentyp_t* basis_datentyp = basis_op->datentyp;
                SEM_symbol_t* symbol = NULL;

                if (basis_datentyp->symbol != NULL)
                {
                    symbol = spf_sem_zone_symbol_suchen(
                        basis_datentyp->symbol->zone,
                        name,
                        true);
                }

                if (!Symbol_Gültig(symbol))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher,
                        semantik->diagnostik,
                        eigenschaft->spanne,
                        basis_datentyp->symbol,
                        name);
                    return sem_ausdruck_ungültig(speicher, knoten);
                }

                Sem_Ausdruck* erg = sem_ausdruck_eigenschaft(
                    speicher,
                    knoten,
                    sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0),
                    basis,
                    symbol);

                return erg;
            }
        }
        break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            SEM_datentyp_t* datentyp = NULL;
            if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung) && erwarteter_datentyp == NULL)
            {
                SEM_symbol_t* symbol = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
                *symbol = sem_symbol_datentyp(
                    speicher,
                    knoten->spanne,
                    SYM_DATENTYP,
                    SYM_BEHANDELT,
                    bis_text("<anonymer datentyp>"),
                    NULL);

                datentyp = sem_datentyp_schablone(speicher, NULL);
                datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
                datentyp->symbol = symbol;
                symbol->datentyp = datentyp;

                SEM_zone_t* z = symbol->zone;
                z->über = semantik->zone;

                g64 versatz = 0;
                g64 größe = 0;

                sem_zone_betreten(speicher, semantik, z);
                {
                    g32 anzahl_eigenschaften = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
                    for (g32 i = 0; i < anzahl_eigenschaften; ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft =
                            bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);

                        Sem_Ausdruck* op = spf_sem_ausdruck_analysieren(speicher, semantik, eigenschaft->ausdruck, NULL);

                        sem_datentyp_schablone_eigenschaft_hinzufügen(
                            speicher,
                            datentyp,
                            op->ausdruck->operand->datentyp,
                            versatz,
                            eigenschaft->name);

                        SEM_symbol_t eigenschaft_symbol = sem_symbol_datentyp(
                            speicher,
                            eigenschaft->spanne,
                            SYM_VARIABLE,
                            SYM_BEHANDELT,
                            eigenschaft->name,
                            op->ausdruck->operand->datentyp);

                        if (!sem_registrieren_symbol(speicher, semantik, z, eigenschaft_symbol.name, &eigenschaft_symbol))
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, eigenschaft->spanne, eigenschaft_symbol.name);
                        }

                        versatz += op->ausdruck->operand->datentyp->größe;
                        größe += op->ausdruck->operand->datentyp->größe;
                    }
                }
                sem_zone_verlassen(semantik);

                datentyp->größe = größe;
                sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
            }

            if (erwarteter_datentyp)
            {
                if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung))
                {
                    SEM_datentyp_t* deklarierter_datentyp = sem_spezifizierung_analysieren(speicher, semantik, ausdruck->kompositum.spezifizierung);

                    if (deklarierter_datentyp == NULL)
                    {
                        spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, knoten->spanne);
                        return sem_ausdruck_ungültig(speicher, knoten);
                    }

                    if (deklarierter_datentyp->symbol != NULL)
                    {
                        sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp->symbol, deklarierter_datentyp, false);
                    }

                    if (!sem_datentypen_kompatibel(deklarierter_datentyp, erwarteter_datentyp, false))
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
                SEM_datentyp_t* deklarierter_datentyp = NULL;

                if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung))
                {
                    deklarierter_datentyp = sem_spezifizierung_analysieren(speicher, semantik, ausdruck->kompositum.spezifizierung);
                    if (deklarierter_datentyp != NULL && deklarierter_datentyp->symbol != NULL)
                    {
                        sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp->symbol, deklarierter_datentyp, false);
                    }
                }

                if (deklarierter_datentyp == NULL)
                {
                    datentyp = sem_datentyp_schablone(speicher, NULL);
                    datentyp->merkmale |= SPF_DATENTYP_MERKMAL_ANONYM;
                    datentyp->ist_abgeschlossen = true;

                    SEM_zone_t* zone = spf_sem_zone(speicher, bis_text("anonyme schablone"), semantik->zone);
                    SEM_symbol_t* datentyp_symbol = sem_symbol_zone(speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, zone->name, zone);
                    datentyp->symbol = sem_registrieren_symbol(speicher, semantik, zone, zone->name, datentyp_symbol);

                    g32 versatz = 0;
                    for (g32 i = 0; i < bis_feld_anzahl(ausdruck->kompositum.eigenschaften); ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* syn_eigenschaft = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
                        if (!syn_eigenschaft->ist_benamt)
                        {
                            spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(speicher, semantik->diagnostik, syn_eigenschaft->spanne);
                            return NULL;
                        }

                        SEM_knoten_t* eigenschaft_op = spf_sem_ausdruck_analysieren(speicher, semantik, syn_eigenschaft->ausdruck, NULL);
                        SEM_datentyp_t* eigenschaft_datentyp = eigenschaft_op->ausdruck->operand->datentyp;
                        if (!Datentyp_Gültig(eigenschaft_datentyp))
                        {
                            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, syn_eigenschaft->spanne);
                            return NULL;
                        }

                        if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, datentyp, eigenschaft_datentyp, versatz, syn_eigenschaft->name))
                        {
                            Annahme(!"eigenschaft konnte nicht hinzugefügt werden!");
                        }
                    }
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

            BIS_Feld(SEM_eigenschaft_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SEM_eigenschaft_t));
            g32 anzahl_eigenschaften                  = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
                if (ausdruck->kompositum.ist_benamt && !eigenschaft->ist_benamt)
                {
                    spf_diagnostik_melden_fehler_alle_benamt(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne);
                    return NULL;
                }

                sem_datentyp_abschließen(speicher, semantik, datentyp->symbol, datentyp, false);

                if (eigenschaft->ist_benamt)
                {
                    w32 gefunden = false;

                    g32 schablone_anzahl_eigenschaften = bis_feld_anzahl(datentyp->schablone.eigenschaften);
                    for (g32 j = 0; j < schablone_anzahl_eigenschaften; ++j)
                    {
                        SEM_datentyp_schablone_eigenschaft_t* schablone_eigenschaft = bis_feld_zgr_element(datentyp->schablone.eigenschaften, j);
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

                    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(datentyp->symbol->zone, eigenschaft->name, false);
                    if (!Symbol_Gültig(symbol))
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne, datentyp->symbol, eigenschaft->name);
                        return NULL;
                    }

                    SEM_eigenschaft_t* sem_eig = sem_eigenschaft(
                        speicher,
                        sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0));
                    bis_feld_zgr_hinzufügen(speicher, &eigenschaften, sem_eig);
                }
            }

            Sem_Ausdruck* erg = sem_ausdruck_kompositum(
                speicher,
                knoten,
                sem_operand_mit_datentyp(speicher, datentyp, SPF_SEM_OPERAND_MERKMAL_0),
                eigenschaften);

            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_REIHE:
        {
            Sem_Ausdruck* min = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.min, NULL);
            Sem_Ausdruck* max = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.max, NULL);
            Sem_Ausdruck* erg = sem_ausdruck_reihe(speicher,
                knoten,
                sem_operand_mit_datentyp(speicher, Datentyp_N64, SPF_DATENTYP_MERKMAL_ARITHMETISCH),
                min, max);
            return erg;
        }
        break;

        case AST_KNOTEN_AUSDRUCK_UNGÜLTIG:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
        }
        break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
            return sem_ausdruck_ungültig(speicher, knoten);
        }
        break;
    }

    return sem_ausdruck_ungültig(speicher, knoten);
}
/* }}} */
/* anweisung analysieren {{{ */
w32 sem_anweisung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t*          semantik,
    SYN_knoten_t*   knoten,
    SEM_datentyp_t* ziel_typ,
    BIS_Feld(Sem_Anweisung*) * anweisungen_behälter)
{
    w32              erg       = false;
    SYN_anweisung_t* anweisung = knoten->anweisung;

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            Sem_Ausdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->ausdruck.ausdruck, NULL);
            if (ausdruck != NULL)
            {
                Sem_Anweisung* sem_ausdruck = sem_anweisung_ausdruck(speicher, knoten, ausdruck);
                bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_ausdruck);
            }
        }
        break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            BIS_Feld(Sem_Anweisung) block_anweisungen = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));
            g32 anzahl_anweisungen = bis_feld_anzahl(anweisung->block.anweisungen);
            for (g32 i = 0; i < anzahl_anweisungen; ++i)
            {
                Spf_Anweisung* syn_anweisung = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                erg = sem_anweisung_analysieren(speicher, semantik, syn_anweisung, ziel_typ, &block_anweisungen) || erg;
                Annahme(sem_anweisung);
                bis_feld_zgr_hinzufügen(speicher, &block_anweisungen, sem_anweisung);
            }

            Sem_Anweisung* block = sem_anweisung_block(speicher, knoten, block_anweisungen);
            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, block);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            Syn_Deklaration* deklaration = anweisung->deklaration.deklaration;
            g32 anzahl_namen = bis_feld_anzahl(deklaration->deklaration->namen);
            for (g32 i = 0; i < anzahl_namen; ++i)
            {
                BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->deklaration->namen, i);
                Sem_Deklaration* sem_deklaration = sem_deklaration_analysieren(speicher, semantik, name, anweisung->deklaration.deklaration);
                Sem_Anweisung* sem_anweisung = sem_anweisung_deklaration(speicher, knoten, sem_deklaration);
                bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
            }
        }
        break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t weiter_markierung = sem_markierung_neu(bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(bis_text("raus"));

            Sem_Ausdruck* bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->solange.bedingung, Datentyp_Bool);

            SEM_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
            BIS_Feld(Sem_Anweisung*) rumpf = bis_feld_zgr(speicher, sizeof(SEM_anweisung_t));
            sem_zone_betreten(speicher, semantik, solange_zone);
            {
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &global_markierungen, &paar);
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->solange.rumpf, ziel_typ, &rumpf) && erg;
                bis_stapel_raus(&global_markierungen);
            }
            sem_zone_verlassen(semantik);

            Sem_Anweisung* sem_anweisung = sem_anweisung_solange(
                speicher,
                knoten,
                bedingung,
                sem_anweisung_block(speicher, NULL, rumpf),
                weiter_markierung,
                raus_markierung);
            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            SEM_symbol_t* für_index_symbol = NULL;

            BIS_text_t weiter_markierung = sem_markierung_neu(bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(bis_text("raus"));
            Sem_Ausdruck* bedingung = NULL;
            BIS_Feld(Sem_Anweisung*) für_rumpf = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));

            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("für"), semantik->zone));
            {
                if (anweisung->für.index != NULL)
                {
                    assert(anweisung->für.index->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER);
                    BIS_text_t für_index_symbol_name = anweisung->für.index->ausdruck->bezeichner.wert;
                    SEM_symbol_t für_index_sym = sem_symbol_datentyp(
                        speicher,
                        anweisung->für.index->spanne,
                        SYM_VARIABLE,
                        SYM_BEHANDELT,
                        für_index_symbol_name,
                        NULL);

                    für_index_symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, für_index_symbol_name, &für_index_sym);
                    if (!für_index_symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, für_index_symbol_name);
                    }
                }
                else
                {
                    SEM_symbol_t für_index_sym = sem_symbol_datentyp(
                        speicher,
                        spf_spanne(),
                        SYM_VARIABLE,
                        SYM_BEHANDELT,
                        bis_text("it"),
                        NULL);

                    für_index_symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, für_index_symbol->name, für_index_symbol);
                    if (!für_index_symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, bis_text("it"));
                    }
                }

                bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->für.bedingung, Datentyp_Bool);
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &global_markierungen, &paar);
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->für.rumpf, ziel_typ, &für_rumpf) && erg;
                bis_stapel_raus(&global_markierungen);
            }
            sem_zone_verlassen(semantik);

            Sem_Anweisung* sem_anweisung = sem_anweisung_für(
                speicher,
                knoten,
                für_index_symbol,
                bedingung,
                sem_anweisung_block(speicher, NULL, für_rumpf),
                weiter_markierung,
                raus_markierung);
            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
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

            Sem_Anweisung* sem_anweisung = sem_anweisung_sprung(
                speicher,
                knoten,
                weiter_markierung);
            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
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

            Sem_Anweisung* sem_anweisung = sem_anweisung_sprung(
                speicher,
                knoten,
                raus_markierung);

            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            if (ziel_typ == NULL)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne);
                return false;
            }

            Sem_Ausdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->res.ausdruck, ziel_typ);

            if (sem_ausdruck_gültig(ausdruck) && ausdruck->ausdruck->operand != NULL
                && ausdruck->ausdruck->operand->datentyp != NULL
                && !sem_datentypen_kompatibel(ziel_typ, ausdruck->ausdruck->operand->datentyp, false))
            {
                SPF_spanne_t spanne = ausdruck->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, ziel_typ, ausdruck->ausdruck->operand->datentyp);
            }

            Sem_Anweisung* sem_anweisung = sem_anweisung_res(
                speicher,
                knoten,
                ausdruck);

            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);

            erg = true;
        }
        break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            Sem_Ausdruck* bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->wenn.bedingung, Datentyp_Bool);
            if (sem_ausdruck_gültig(bedingung) && bedingung->ausdruck->operand->datentyp != NULL
                && bedingung->ausdruck->operand->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(speicher, semantik->diagnostik, knoten->spanne);
            }

            BIS_Feld(Sem_Anweisung*) rumpf = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));
            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text(""), semantik->zone));
            {
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.rumpf, ziel_typ, &rumpf);
            }
            sem_zone_verlassen(semantik);

            BIS_Feld(Sem_Anweisung*) sonst = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));
            if (anweisung->wenn.alternative)
            {
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.alternative, ziel_typ, &sonst) && erg;
            }

            Sem_Anweisung* sem_anweisung = sem_anweisung_wenn(
                speicher,
                knoten,
                bedingung,
                sem_anweisung_block(speicher, NULL, rumpf),
                sem_anweisung_block(speicher, NULL, sonst));

            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            Sem_Ausdruck* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->weiche.ausdruck, NULL);

            BIS_Feld(SEM_muster_t) muster = bis_feld_zgr(speicher, sizeof(SEM_muster_t));
            g32 anzahl_muster = bis_feld_anzahl(anweisung->weiche.muster);
            for (g32 i = 0; i < anzahl_muster; ++i)
            {
                SYN_muster_t* syn_muster = bis_feld_zgr_element(anweisung->weiche.muster, i);
                Sem_Ausdruck* sem_ausdruck = NULL;
                BIS_Feld(Sem_Anweisung*) rumpf = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));

                sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("muster"), semantik->zone));
                {
                    SEM_datentyp_t* muster_dt = NULL;
                    if (sem_ausdruck_gültig(ausdruck) && ausdruck->ausdruck->operand != NULL)
                    {
                        muster_dt = ausdruck->ausdruck->operand->datentyp;
                    }
                    sem_ausdruck = sem_muster_analysieren(speicher, semantik, syn_muster->muster, muster_dt);
                    erg = sem_anweisung_analysieren(speicher, semantik, syn_muster->anweisung, ziel_typ, &rumpf) && erg;
                }
                sem_zone_verlassen(semantik);

                Sem_Anweisung* rumpf_anweisung = sem_anweisung_block(speicher, NULL, rumpf);
                bis_feld_zgr_hinzufügen(speicher, &muster, sem_muster(speicher, syn_muster, sem_ausdruck, rumpf_anweisung));
            }

            Sem_Anweisung* sem_anweisung = sem_anweisung_weiche(
                speicher,
                knoten,
                ausdruck,
                muster);

            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            Sem_Ausdruck* links = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->zuweisung.links, NULL);
            SEM_datentyp_t* erwartet = NULL;
            if (sem_ausdruck_gültig(links))
            {
                if (links->ausdruck->operand != NULL)
                {
                    erwartet = links->ausdruck->operand->datentyp;
                }
                if (erwartet != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, erwartet->symbol, erwartet, false);
                }
            }
            else
            {
                SPF_spanne_t spanne = anweisung->zuweisung.links->spanne;
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(speicher, semantik->diagnostik, spanne, anweisung->zuweisung.links);
            }

            Sem_Ausdruck* rechts = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->zuweisung.rechts, erwartet);
            if (sem_ausdruck_gültig(rechts))
            {
                if (rechts->ausdruck->operand != NULL && rechts->ausdruck->operand->datentyp != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, rechts->ausdruck->operand->datentyp->symbol, rechts->ausdruck->operand->datentyp, false);
                }
            }
            else
            {
                SPF_spanne_t spanne = anweisung->zuweisung.rechts->spanne;
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(speicher, semantik->diagnostik, spanne, anweisung->zuweisung.rechts);
            }

            if (sem_ausdruck_gültig(links) && sem_ausdruck_gültig(rechts)
                && links->ausdruck->operand != NULL && rechts->ausdruck->operand != NULL
                && links->ausdruck->operand->datentyp != NULL && rechts->ausdruck->operand->datentyp != NULL
                && !sem_datentypen_kompatibel(links->ausdruck->operand->datentyp, rechts->ausdruck->operand->datentyp, false))
            {
                SPF_spanne_t spanne = rechts->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher,
                    semantik->diagnostik,
                    spanne,
                    links->ausdruck->operand->datentyp,
                    rechts->ausdruck->operand->datentyp);
            }

            Sem_Anweisung* sem_anweisung = sem_anweisung_zuweisung(
                speicher,
                knoten,
                anweisung->zuweisung.op,
                links,
                rechts);

            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            BIS_Feld(Sem_Anweisung*) final_anweisung = bis_feld_zgr(speicher, sizeof(Sem_Anweisung));
            sem_anweisung_analysieren(speicher, semantik, anweisung->final.anweisung, ziel_typ, &final_anweisung);

            Sem_Anweisung* sem_anweisung = sem_anweisung_final(
                speicher,
                knoten,
                sem_anweisung_block(speicher, knoten, final_anweisung));

            bis_feld_zgr_hinzufügen(speicher, anweisungen_behälter, sem_anweisung);
        }
        break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_anweisung(speicher, semantik->diagnostik, knoten->spanne, knoten);
        }
        break;
    }

    return erg;
}
/* }}} */
void sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname)
{
    FILE* datei;
    char* inhalt = NULL;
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
    SYN_asb_t asb = spf_syn_starten(syntax_neu, 0);

    SEM_zone_t* global_neu = spf_sem_zone(speicher, bis_text("import"), semantik->system);
    SEM_t* semantik_neu = sem_neu(speicher, &asb, semantik->system, global_neu);
    SEM_asb_t* sem_asb = sem_starten(schöpfer, semantik_neu, false);

    g32 anzahl_symbole = bis_feld_anzahl(semantik_neu->global->symbole);
    for (g32 i = 0; i < anzahl_symbole; ++i)
    {
        SEM_symbol_t* symbol = bis_feld_zgr_element(semantik_neu->global->symbole, i);
        if (!sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol))
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, symbol->spanne, symbol->name);
        }
    }
}

SEM_symbol_t*
sem_registrieren_symbol(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_zone_t* zone,
    BIS_text_t name,
    SEM_symbol_t* symbol)
{
    if (zone == NULL)
    {
        return sem_symbol_ungültig(speicher, spf_spanne(), 0);
    }

    SEM_symbol_t* erg = spf_sem_zone_symbol_registrieren(speicher, zone, name, symbol);
    return erg;
}

void sem_zone_betreten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone)
{
    // ACHTUNG: an dieser stelle geht uns die vorher aktive zone verloren,
    // wenn die übergebene zone ihren über nicht gesetzt hat.
    if (zone == NULL)
    {
        zone = spf_sem_zone(speicher, bis_text(""), NULL);
    }

    semantik->zone = zone;
}

void sem_zone_verlassen(SEM_t* semantik)
{
    semantik->zone = semantik->zone->über;
}

w32 sem_operanden_kompatibel(SEM_operand_t* ziel, SEM_operand_t* quelle)
{
    return false;
}

void sem_system_zone_init(BIS_speicher_t* speicher, SEM_zone_t* zone)
{
#define I(N, D, A, M, G) \
    {                     \
        Datentyp_##D = speicher->Anfordern(speicher, sizeof(SEM_datentyp_t)); \
        *Datentyp_##D = (SEM_datentyp_t) {.art = A, .merkmale = M, .größe = G, .ist_abgeschlossen = true}; \
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_DATENTYP, SYM_BEHANDELT, bis_text(#N), Datentyp_##D); \
        SEM_symbol_t* sym_##N = spf_sem_zone_symbol_registrieren(speicher, zone, bis_text(#N), &sym); \
        Datentyp_##D->symbol  = sym_##N; \
    }

    I(n8, N8, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 1);
    I(n16, N16, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 2);
    I(n32, N32, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 4);
    I(n64, N64, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 8);
    I(n128, N128, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 16);

    I(g8, G8, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 1);
    I(g16, G16, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 2);
    I(g32, G32, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 4);
    I(g64, G64, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 8);
    I(g128, G128, SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 16);

    I(d32, D32, SPF_DATENTYP_ART_DEZIMAL_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 4);
    I(d64, D64, SPF_DATENTYP_ART_DEZIMAL_ZAHL, SPF_DATENTYP_MERKMAL_ARITHMETISCH|SPF_DATENTYP_MERKMAL_INTRINSISCH, 8);

    I(text, Text, SPF_DATENTYP_ART_TEXT, SPF_DATENTYP_MERKMAL_INTRINSISCH, 8);
    I(bool, Bool, SPF_DATENTYP_ART_BOOL, SPF_DATENTYP_MERKMAL_INTRINSISCH, 4);
    I(einheit, Einheit, SPF_DATENTYP_ART_EINHEIT, SPF_DATENTYP_MERKMAL_INTRINSISCH, 0);
#undef I

    /* wahr */ {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_WAHR);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, Datentyp_Bool);
        Symbol_Wahr = spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    /* unwahr */ {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_UNWAHR);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, Datentyp_Bool);
        Symbol_Unwahr = spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    /* nichts */ {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_NICHTS);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, Datentyp_Einheit);
        spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }
}

BIS_text_t
sem_markierung_neu(BIS_text_t markierung)
{
    char erg[1024];
    sprintf(erg, "%s_%d", markierung.daten, global_semantik_markierung_index++);

    return bis_text(erg);
}
