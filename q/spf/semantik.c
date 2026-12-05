#include "spf/semantik.h"

#include "bis/feld.h"
#include "bis/paar.h"
#include "bis/stapel.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/diagnostik.h"
#include "spf/lexer.h"
#include "spf/schlüsselwörter.h"
#include "spf/symbol.h"
#include "spf/syntax.h"
#include "spf/zone.h"

#include <stdio.h>
#include <stdlib.h>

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
    semantik->asb = asb;
    semantik->system = system;
    semantik->global = global;
    semantik->zone = semantik->global;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->schablonen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    semantik->hauptmethode = NULL;
    semantik->markierung_index = 0;
    semantik->markierungen = bis_stapel(speicher, sizeof(BIS_paar_text_t));
}

void
sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode)
{
    sem_importe_registrieren(schöpfer, semantik);
    sem_deklarationen_registrieren(schöpfer->pspeicher, semantik);
    sem_symbole_analysieren(schöpfer->pspeicher, semantik, mit_hauptmethode);
    sem_datentypen_abschließen(schöpfer->pspeicher, semantik);

    if (mit_hauptmethode)
    {
        if (semantik->hauptmethode == NULL)
        {
            spf_diagnostik_melden_fehler_hauptmethode_fehlt(schöpfer->pspeicher, semantik->diagnostik, bis_text(SSS_HAUPTMETHODE));
            return;
        }

        sem_globale_anweisungen_der_hauptmethode_zuordnen(schöpfer->pspeicher, semantik);
    }
    else
    {
        sem_globale_anweisungen_analysieren(schöpfer->pspeicher, semantik);
    }
}

void sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    // @AUFGABE: zirkuläre importe verhindern
    g32 anzahl_anweisungen = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_anweisungen; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            sem_import_verarbeiten(schöpfer, semantik, anweisung->anweisung->import.dateiname);
        }

        else if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            Syn_Deklaration* deklaration = SynAnw_Dekl(anweisung).deklaration;
            if (deklaration->art != AST_KNOTEN_DEKLARATION_IMPORT)
            {
                continue;
            }

            BIS_text_t dateiname = SynAusdr_Import(SynDekl_Import(deklaration).ausdruck).dateiname;

            Syn_Ausdruck* name_knoten = bis_feld_zgr_element(deklaration->deklaration->namen, 0);
            if (name_knoten == NULL || name_knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                spf_diagnostik_melden_fehler_bezeichner_erwartet(
                    schöpfer->pspeicher, semantik->diagnostik, deklaration->spanne);
                continue;
            }
            BIS_text_t name = SynAusdr_Text(name_knoten).wert;

            BIS_datei_t datei;

            if (!schöpfer->bs.DateiEinlesen(dateiname, &datei))
            {
                spf_diagnostik_melden_fehler_datei_einlesen(
                    schöpfer->pspeicher, semantik->diagnostik, dateiname);
                continue;
            }

            SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, dateiname, datei.inhalt);
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

            SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, dateiname, glieder);
            SYN_asb_t* asb = spf_syn_starten(syntax_neu, 0);

            SEM_zone_t* global_neu = spf_sem_zone(schöpfer->pspeicher, name, semantik->system);
            SEM_t* semantik_neu = sem_neu(schöpfer->pspeicher, asb, semantik->system, global_neu);
            sem_starten(schöpfer, semantik_neu, false);
            SEM_symbol_t* symbol = sem_symbol_zone(
                schöpfer->pspeicher,
                deklaration->spanne,
                SYM_MODUL, SYM_BEHANDELT, name, global_neu);

            deklaration->deklaration->symbol = symbol;

            if (!sem_registrieren_symbol(schöpfer->pspeicher, semantik, semantik->zone, symbol->name, symbol))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    schöpfer->pspeicher, semantik->diagnostik, deklaration->spanne, name);
            }
        }
    }
}

void sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 anweisung_idx = 0; anweisung_idx < anzahl_elemente; ++anweisung_idx)
    {
        Syn_Anweisung* knoten = bis_feld_zgr_element(semantik->asb->anweisungen, anweisung_idx);
        if (knoten->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_anweisung_t* anweisung = knoten->anweisung;
        Syn_Deklaration* dekl_knoten = anweisung->deklaration.deklaration;
        if (dekl_knoten == NULL)
        {
            continue;
        }
        SYN_deklaration_t* deklaration = dekl_knoten->deklaration;

        g32 anzahl_namen = bis_feld_anzahl(deklaration->namen);
        for (g32 namen_idx = 0; namen_idx < anzahl_namen; ++namen_idx)
        {
            Syn_Ausdruck* name_knoten = bis_feld_zgr_element(deklaration->namen, namen_idx);
            BIS_text_t name = SynAusdr_Text(name_knoten).wert;

            switch (dekl_knoten->art)
            {
                case AST_KNOTEN_DEKLARATION_IMPORT:
                {
                    // INFO: deklaration "import" wird bereits in der methode importe_registrieren behandelt.
                } break;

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
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    dekl_knoten->symbol = deklaration->symbol;
                    dekl_knoten->datentyp = deklaration->symbol->datentyp;
                } break;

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

                    dekl_knoten->symbol = datentyp->symbol;
                    dekl_knoten->datentyp = datentyp;
                } break;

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

                    dekl_knoten->symbol = datentyp->symbol;
                    dekl_knoten->datentyp = datentyp;
                } break;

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
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                    }

                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol   = datentyp->symbol;

                    dekl_knoten->symbol = datentyp->symbol;
                    dekl_knoten->datentyp = datentyp;
                } break;

                default:
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(
                        speicher, semantik->diagnostik, dekl_knoten->spanne, dekl_knoten);
                    return;
                } break;
            }
        }
    }
}

void sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, bool mit_hauptmethode)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        Syn_Deklaration* knoten = anweisung->anweisung->deklaration.deklaration;
        SEM_symbol_t* symbol = knoten->deklaration->symbol;
        if (!symbol) continue;

        if (mit_hauptmethode)
        {
            if (bis_text_ist_gleich(symbol->name, bis_text(SSS_HAUPTMETHODE)) &&
                symbol->art == SYM_ROUTINE)
            {
                semantik->hauptmethode = knoten;
            }
        }

        sem_symbol_analysieren(speicher, semantik, symbol, knoten);
    }
}

void
sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    if (symbol->status == SYM_BEHANDELT)
    {
        return;
    }

    if (symbol->status == SYM_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }

    symbol->status = SYM_IN_BEHANDLUNG;

    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            sem_variable_analysieren(speicher, semantik, symbol, knoten);
        } break;

        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            sem_routine_analysieren(speicher, semantik, symbol, knoten);
        } break;

        case AST_KNOTEN_DEKLARATION_OPTION:
        {
            sem_option_analysieren(speicher, semantik, symbol, knoten);
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        {
            sem_schablone_analysieren(speicher, semantik, symbol, knoten, false);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }

    symbol->status = SYM_BEHANDELT;
    knoten->symbol = symbol;
}

void
sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    if (semantik == NULL || semantik->hauptmethode == NULL)
    {
        return;
    }
    SYN_knoten_t* hauptmethode = semantik->hauptmethode;

    BIS_Feld(Syn_Anweisung) anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_LADE
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            continue;
        }

        sem_anweisung_analysieren(speicher, semantik, anweisung, NULL);
        bis_feld_zgr_hinzufügen(speicher, &anweisungen, anweisung);
    }

    Syn_Anweisung* rumpf = hauptmethode->deklaration->routine.ausdruck->ausdruck->routine.rumpf;
    bis_feld_zgr_hinzufügen(speicher, &anweisungen, rumpf);

    SYN_knoten_t* block = syn_anweisung_block(speicher, spf_spanne_bereich(rumpf->spanne, rumpf->spanne), anweisungen);
    hauptmethode->deklaration->routine.ausdruck->ausdruck->routine.rumpf = block;
}

void
sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_LADE
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            continue;
        }

        sem_anweisung_analysieren(speicher, semantik, anweisung, NULL);
    }
}

void
sem_variable_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    SEM_datentyp_t* datentyp = NULL;

    if (Spezifizierung_Gültig(SynDekl(knoten)->spezifizierung))
    {
        datentyp = sem_spezifizierung_analysieren(speicher, semantik, SynDekl(knoten)->spezifizierung);
        sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
    }

    Syn_Ausdruck* init = SynDekl(knoten)->initialisierung;
    if (Ausdruck_Gültig(init))
    {
        sem_ausdruck_analysieren(speicher, semantik, init, datentyp);
        if (!Datentyp_Gültig(datentyp))
        {
            datentyp = init->datentyp;
        }
        else
        {
            if (!sem_datentypen_kompatibel(datentyp, init->datentyp, false))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher,
                    semantik->diagnostik,
                    init->spanne,
                    datentyp,
                    init->datentyp);
            }
        }
    }

    if (!Datentyp_Gültig(datentyp))
    {
        spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, knoten->spanne);
    }

    knoten->symbol = symbol;
    knoten->datentyp = datentyp;
}

void
sem_routine_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    SEM_datentyp_t* datentyp = symbol->datentyp;
    Syn_Ausdruck* routine = SynDekl(knoten)->routine.ausdruck;
    BIS_feld_t parameter_liste = routine->ausdruck->routine.parameter;

    SEM_zone_t* z = symbol->zone;
    z->über = semantik->zone;
    sem_zone_betreten(speicher, semantik, z);

    g32 anzahl_parameter = bis_feld_anzahl(parameter_liste);
    BIS_Feld(SEM_symbol_t) parameter_symbole = bis_feld_zgr(speicher, sizeof(SEM_symbol_t));
    for (g32 i = 0; i < anzahl_parameter; ++i)
    {
        Syn_Deklaration* p = bis_feld_zgr_element(parameter_liste, i);
        SEM_datentyp_t* p_dt = sem_spezifizierung_analysieren(
            speicher, semantik, SynDekl(p)->spezifizierung);

        if (!Datentyp_Gültig(p_dt))
        {
            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, p->spanne);
            return;
        }

        if (Symbol_Gültig(p_dt->symbol))
        {
            sem_datentyp_abschließen(speicher, semantik, p_dt->symbol, p_dt, false);
        }

        Syn_Ausdruck* p_init = p->deklaration->initialisierung;
        if (Ausdruck_Gültig(p_init))
        {
            sem_ausdruck_analysieren(speicher, semantik, p_init, p_dt);
        }

        Syn_Ausdruck* name_knoten = bis_feld_zgr_element(p->deklaration->namen, 0);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;

        SEM_symbol_t parameter_symbol = sem_symbol_datentyp(
            speicher,
            p->spanne,
            SYM_VARIABLE,
            SYM_BEHANDELT,
            name,
            p_dt);

        SEM_symbol_t* p_sym = sem_registrieren_symbol(
            speicher, semantik, symbol->zone, parameter_symbol.name, &parameter_symbol);

        if (!p_sym)
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                speicher,
                semantik->diagnostik, p->spanne, parameter_symbol.name);

            return;
        }

        SEM_datentyp_t* pd_dt = bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.parameter, p_dt);

        p->datentyp = p_dt;
        p->symbol = p_sym;
    }

    SEM_datentyp_t* rückgabe = Datentyp_Einheit;
    if (Spezifizierung_Gültig(SynAusdr_Routine(routine).rückgabe))
    {
        rückgabe = sem_spezifizierung_analysieren(speicher, semantik, SynAusdr_Routine(routine).rückgabe);
    }

    datentyp->routine.rückgabe = rückgabe;

    // INFO: eine funktionsdeklaration kann ohne rumpf auskommen.
    if (Anweisung_Gültig(routine->ausdruck->routine.rumpf))
    {
        w32 erg = sem_anweisung_analysieren(speicher, semantik, routine->ausdruck->routine.rumpf, datentyp->routine.rückgabe);

        if (!erg && rückgabe != Datentyp_Einheit)
        {
            spf_diagnostik_melden_fehler_rückgabe_fehlt(speicher, semantik->diagnostik, routine->ausdruck->routine.rückgabe->spanne);
        }
    }

    sem_zone_verlassen(semantik);
}

void
sem_option_analysieren(BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* deklaration)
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
            Syn_Deklaration* eigenschaft = bis_feld_zgr_element(option->ausdruck->option.eigenschaften, i);

            // @INFO: standardmäßig den datentyp auf g32 setzen. falls der datentyp
            // explizit durch benutzer gesetzt wurde, wird der datentyp entsprechend
            // überschrieben.
            SEM_datentyp_t* dt = Datentyp_G32;
            if (Spezifizierung_Gültig(eigenschaft->deklaration->spezifizierung))
            {
                dt = sem_spezifizierung_analysieren(speicher, semantik, eigenschaft->deklaration->spezifizierung);
            }

            if (Ausdruck_Gültig(eigenschaft->deklaration->initialisierung))
            {
                sem_ausdruck_analysieren(speicher, semantik, eigenschaft->deklaration->initialisierung, dt);
            }
        }
    }
    sem_zone_verlassen(semantik);

    sem_datentyp_abschließen(speicher, semantik, symbol, datentyp, false);
}

void
sem_schablone_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten,
    w32 zirkularität_ignorieren)
{
    if (!symbol) return;

    SEM_datentyp_t* datentyp = symbol->datentyp;

    if (!datentyp) return;

    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT
    ||  (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG
        &&  zirkularität_ignorieren))
    {
        return;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }

    datentyp->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;

    g64 größe = 0;
    g64 versatz = 0;

    SEM_zone_t* z = symbol->zone;
    z->über = semantik->zone;

    sem_zone_betreten(speicher, semantik, z);
    {
        g32 anzahl_elemente = bis_feld_anzahl(knoten->deklaration->schablone.eigenschaften);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            SYN_knoten_t* eigenschaft = bis_feld_zgr_element(knoten->deklaration->schablone.eigenschaften, i);
            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);

            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                Syn_Ausdruck* name_knoten = bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                BIS_text_t name = SynAusdr_Text(name_knoten).wert;

                sem_deklaration_analysieren(speicher, semantik, name, eigenschaft);
                größe += eigenschaft->datentyp->größe;

                if (!sem_datentyp_schablone_eigenschaft_hinzufügen(
                        speicher, datentyp, eigenschaft->datentyp, versatz, name))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                        speicher, semantik->diagnostik, knoten->spanne, name);
                    return;
                }

                versatz += eigenschaft->datentyp->größe;
            }
        }
    }
    sem_zone_verlassen(semantik);

    datentyp->größe = größe;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    datentyp->ist_abgeschlossen = true;
}

void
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

            muster->datentyp = datentyp;
            muster->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol.name, &symbol);

            if (!muster->symbol)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, muster->spanne, name);
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            if (datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_kompositum_ohne_schablone(speicher, semantik->diagnostik, muster->spanne, datentyp, muster);
            }

            SEM_datentyp_t* schablone = datentyp;
            SYN_knoten_t* kompositum = muster;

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

                        sem_ausdruck_analysieren(
                            speicher, semantik, kompositum_eigenschaft->ausdruck, schablone_eigenschaft->datentyp);

                        if (sem_datentypen_kompatibel(schablone_eigenschaft->datentyp, kompositum_eigenschaft->ausdruck->datentyp, false) == SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL)
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                                speicher,
                                semantik->diagnostik,
                                kompositum_eigenschaft->ausdruck->spanne,
                                schablone_eigenschaft->datentyp, SynAusdr(kompositum_eigenschaft)->datentyp);
                        }

                        eigenschaft_gefunden = true;
                        SynAusdr(kompositum_eigenschaft)->symbol = symbol_zgr;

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
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, muster->spanne, muster);
        } break;
    }
}

void
sem_deklaration_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_text_t name,
    SYN_knoten_t* knoten)
{
    SYN_deklaration_t* deklaration = knoten->deklaration;
    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            Syn_Spezifizierung* spezifizierung = deklaration->spezifizierung;
            Syn_Ausdruck* syn_init = deklaration->initialisierung;

            SEM_datentyp_t* dt_spez = NULL;
            if (Spezifizierung_Gültig(spezifizierung))
            {
                dt_spez = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung);
                if (dt_spez != NULL && dt_spez->symbol != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, dt_spez->symbol, dt_spez, false);
                }
            }

            SEM_datentyp_t* dt_init = dt_spez;
            if (Ausdruck_Gültig(syn_init))
            {
                sem_ausdruck_analysieren(speicher, semantik, syn_init, dt_spez);
                if (syn_init->datentyp != NULL)
                {
                    dt_init = syn_init->datentyp;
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

            knoten->symbol = sym_zgr;
            knoten->datentyp = datentyp;
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        {
            bis_feld_zgr_hinzufügen(speicher, &semantik->schablonen, deklaration);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }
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
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            SYN_spezifizierung_t* feld = spezifizierung;
            SEM_datentyp_t* basis_datentyp = sem_spezifizierung_analysieren(speicher, semantik, feld->feld.basis);
            SEM_datentyp_t* index_datentyp = NULL;

            if (feld->feld.index)
            {
                sem_ausdruck_analysieren(speicher, semantik, feld->feld.index, NULL);

                if (Datentyp_Gültig(feld->feld.index->datentyp))
                {
                    index_datentyp = feld->feld.index->datentyp;
                }
            }

            SEM_datentyp_t* erg = sem_datentyp_feld(speicher, basis_datentyp, index_datentyp);
            return erg;
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            SEM_datentyp_t* basis_datentyp =
                sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->zeiger.basis);
            SEM_datentyp_t* erg = sem_datentyp_zeiger(speicher, basis_datentyp);
            return erg;
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            SEM_datentyp_t* rückgabe = NULL;

            BIS_Feld(SEM_datentyp_t) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t));
            g32 anzahl_parameter = bis_feld_anzahl(spezifizierung->routine.parameter);
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SYN_knoten_t* param = bis_feld_zgr_element(spezifizierung->routine.parameter, i);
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
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_spezifizierung(speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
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
        if (!symbol || !symbol->datentyp) continue;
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
    if (!datentyp)
    {
        return;
    }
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
            if (basis != NULL)
            {
                sem_datentyp_abschließen(speicher, semantik, basis->symbol, basis, true);
            }
        }
        break;

            /*default: assert(!"implementieren"); break;*/
    }
}

/* ausdruck analysieren {{{ */
void
sem_ausdruck_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    if (knoten == NULL)
    {
        return;
    }
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL|SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            knoten->datentyp = Datentyp_D32;
            knoten->symbol = Datentyp_D32->symbol;
            knoten->wert = bis_wert_d32(speicher, ausdruck->dezimalzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL|SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            knoten->datentyp = Datentyp_G32;
            knoten->symbol = Datentyp_G32->symbol;
            knoten->wert = bis_wert_g32(speicher, ausdruck->ganzzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL;
            knoten->datentyp = Datentyp_Text;
            knoten->symbol = Datentyp_Text->symbol;
            knoten->wert = bis_wert_text(speicher, ausdruck->text.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            SEM_symbol_t* symbol = sem_bezeichner_analysieren(speicher, semantik, ausdruck->bezeichner.wert);
            if (!Symbol_Gültig(symbol))
            {
                spf_diagnostik_melden_fehler_unbekannter_bezeichner(speicher, semantik->diagnostik, knoten->spanne, ausdruck->bezeichner.wert);
                return;
            }

            g32 merkmale = 0;
            if (symbol->datentyp && sem_datentyp_ist_arithmetisch(symbol->datentyp))
            {
                merkmale = SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }

            knoten->merkmale = merkmale;
            knoten->datentyp = symbol->datentyp;
            knoten->symbol = symbol;
        } break;

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.basis, NULL);
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.index, NULL);

            knoten->datentyp = ausdruck->index.basis->datentyp;
        } break;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->unär.ausdruck, NULL);
        } break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            Syn_Ausdruck* links = ausdruck->binär.links;
            Syn_Ausdruck* rechts = ausdruck->binär.rechts;

            sem_ausdruck_analysieren(speicher, semantik, links, NULL);
            sem_ausdruck_analysieren(speicher, semantik, rechts, NULL);

            if (!Datentyp_Gültig(links->datentyp) || !Datentyp_Gültig(rechts->datentyp))
            {
                break;
            }

            if ((ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_ADDITION
            &&  ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_MODULO)
            ||  (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS
            &&  ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS))
            {
                if (!sem_datentyp_ist_arithmetisch(links->datentyp))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                        speicher,
                        semantik->diagnostik,
                        ausdruck->binär.links->spanne);

                    return;
                }

                if (!sem_datentyp_ist_arithmetisch(rechts->datentyp))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                        speicher, semantik->diagnostik, ausdruck->binär.rechts->spanne);
                    return;
                }

                if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        links->datentyp,
                        rechts->datentyp);
                    return;
                }
            }
            else if (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_GLEICH
            &&       ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH)
            {
                if (!sem_datentypen_kompatibel(
                        links->datentyp,
                        rechts->datentyp,
                        false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        links->datentyp,
                        rechts->datentyp);

                    return;
                }
            }
            else
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(
                    speicher, semantik->diagnostik, knoten->spanne, knoten);

                return;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            Syn_Ausdruck* basis = ausdruck->aufruf.basis;
            sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

            if (basis->symbol == NULL)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return;
            }

            if (basis->symbol->art != SYM_ROUTINE)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return;
            }

            if (basis->datentyp == NULL)
            {
                return;
            }

            g32 anzahl_parameter = bis_feld_anzahl(basis->datentyp->routine.parameter);
            g32 anzahl_argumente = bis_feld_anzahl(ausdruck->aufruf.argumente);

            if (anzahl_parameter != anzahl_argumente)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
                return;
            }

            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SEM_datentyp_t* parameter = bis_feld_zgr_element(basis->datentyp->routine.parameter, i);
                SYN_knoten_t* argument = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
                sem_ausdruck_analysieren(speicher, semantik, argument, parameter);

                if (!sem_datentypen_kompatibel(
                        parameter,
                        argument->datentyp,
                        false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher,
                        semantik->diagnostik,
                        argument->spanne,
                        parameter,
                        argument->datentyp);

                    continue;
                }
            }

            SEM_datentyp_t* rückgabe = basis->datentyp->routine.rückgabe;
            if (rückgabe == NULL)
            {
                basis->datentyp->routine.rückgabe = Datentyp_Einheit;
            }

            knoten->datentyp = rückgabe;
        } break;

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            Syn_Ausdruck* basis = ausdruck->eigenschaft.basis;
            Syn_Ausdruck* eigenschaft = ausdruck->eigenschaft.eigenschaft;

            sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

            if (basis->symbol != NULL
            &&  basis->symbol->art == SYM_MODUL)
            {
                //
            }
            else
            {
                if (!Datentyp_Gültig(basis->datentyp))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher,
                        semantik->diagnostik,
                        knoten->spanne,
                        NULL,
                        bis_text("eigenschaft"));
                    return;
                }

                sem_datentyp_abschließen(speicher, semantik, basis->symbol, basis->datentyp, false);

                if (eigenschaft->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                {
                    return;
                }

                BIS_text_t name = eigenschaft->ausdruck->bezeichner.wert;
                if (basis->datentyp->symbol != NULL)
                {
                    eigenschaft->symbol = spf_sem_zone_symbol_suchen(
                        basis->datentyp->symbol->zone,
                        name,
                        true);
                }

                if (!Symbol_Gültig(eigenschaft->symbol))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher,
                        semantik->diagnostik,
                        eigenschaft->spanne,
                        basis->datentyp->symbol,
                        name);
                    return;
                }
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung) && erwarteter_datentyp == NULL)
            {
                knoten->symbol = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
                *knoten->symbol = sem_symbol_datentyp(
                    speicher,
                    knoten->spanne,
                    SYM_DATENTYP,
                    SYM_BEHANDELT,
                    bis_text("<kompositum datentyp>"),
                    NULL);

                knoten->datentyp = sem_datentyp_schablone(speicher, NULL);

                SEM_datentyp_t* datentyp = knoten->datentyp;
                SEM_symbol_t* symbol = knoten->symbol;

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

                        sem_ausdruck_analysieren(speicher, semantik, eigenschaft->ausdruck, NULL);

                        sem_datentyp_schablone_eigenschaft_hinzufügen(
                            speicher,
                            datentyp,
                            eigenschaft->ausdruck->datentyp,
                            versatz,
                            eigenschaft->name);

                        SEM_symbol_t eigenschaft_symbol = sem_symbol_datentyp(
                            speicher,
                            eigenschaft->spanne,
                            SYM_VARIABLE,
                            SYM_BEHANDELT,
                            eigenschaft->name,
                            eigenschaft->ausdruck->datentyp);

                        eigenschaft->ausdruck->symbol = sem_registrieren_symbol(speicher, semantik, z, eigenschaft_symbol.name, &eigenschaft_symbol);

                        if (!sem_registrieren_symbol(speicher, semantik, z, eigenschaft_symbol.name, &eigenschaft_symbol))
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, eigenschaft->spanne, eigenschaft_symbol.name);
                        }

                        versatz += eigenschaft->ausdruck->datentyp->größe;
                        größe += eigenschaft->ausdruck->datentyp->größe;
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
                        return;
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
                        return;
                    }
                }

                knoten->datentyp = erwarteter_datentyp;
            }
            else
            {
                SEM_datentyp_t* deklarierter_datentyp = NULL;

                if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung))
                {
                    deklarierter_datentyp = sem_spezifizierung_analysieren(
                        speicher, semantik, ausdruck->kompositum.spezifizierung);

                    if (deklarierter_datentyp != NULL && deklarierter_datentyp->symbol != NULL)
                    {
                        sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp->symbol, deklarierter_datentyp, false);
                    }
                }

                if (deklarierter_datentyp == NULL)
                {
                    knoten->datentyp = sem_datentyp_schablone(speicher, NULL);
                    SEM_datentyp_t* datentyp = knoten->datentyp;

                    datentyp->merkmale |= SPF_DATENTYP_MERKMAL_ANONYM;
                    datentyp->ist_abgeschlossen = true;

                    SEM_zone_t* zone = spf_sem_zone(speicher, bis_text("anonyme schablone"), semantik->zone);

                    SEM_symbol_t* datentyp_symbol = sem_symbol_zone(
                        speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, zone->name, zone);

                    datentyp->symbol = sem_registrieren_symbol(speicher, semantik, zone, zone->name, datentyp_symbol);

                    g32 versatz = 0;
                    for (g32 i = 0; i < bis_feld_anzahl(ausdruck->kompositum.eigenschaften); ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* syn_eigenschaft =
                            bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);

                        if (!syn_eigenschaft->ist_benamt)
                        {
                            spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(
                                speicher, semantik->diagnostik, syn_eigenschaft->spanne);
                            return;
                        }

                        sem_ausdruck_analysieren(speicher, semantik, syn_eigenschaft->ausdruck, NULL);
                        SEM_datentyp_t* eigenschaft_datentyp = syn_eigenschaft->ausdruck->datentyp;

                        if (!Datentyp_Gültig(eigenschaft_datentyp))
                        {
                            spf_diagnostik_melden_fehler_datentyp_ermitteln(
                                speicher, semantik->diagnostik, syn_eigenschaft->spanne);
                            return;
                        }

                        if (!sem_datentyp_schablone_eigenschaft_hinzufügen(
                                speicher, datentyp, eigenschaft_datentyp, versatz, syn_eigenschaft->name))
                        {
                            spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                                speicher, semantik->diagnostik, syn_eigenschaft->spanne, syn_eigenschaft->name);
                            return;
                        }
                    }
                }
                else
                {
                    knoten->datentyp = deklarierter_datentyp;
                }
            }

            if (ausdruck->kompositum.ist_benamt && knoten->datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_benamte_eigenschaft(speicher, semantik->diagnostik, knoten->spanne);
                return;
            }

            g32 anzahl_eigenschaften = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* eigenschaft =
                    bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);

                if (ausdruck->kompositum.ist_benamt && !eigenschaft->ist_benamt)
                {
                    spf_diagnostik_melden_fehler_alle_benamt(
                        speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne);
                    return;
                }

                sem_datentyp_abschließen(speicher, semantik, knoten->datentyp->symbol, knoten->datentyp, false);

                sem_ausdruck_analysieren(speicher, semantik, eigenschaft->ausdruck, NULL);

                if (eigenschaft->ist_benamt)
                {
                    w32 gefunden = false;

                    g32 schablone_anzahl_eigenschaften = bis_feld_anzahl(knoten->datentyp->schablone.eigenschaften);
                    for (g32 j = 0; j < schablone_anzahl_eigenschaften; ++j)
                    {
                        SEM_datentyp_schablone_eigenschaft_t* schablone_eigenschaft =
                            bis_feld_zgr_element(knoten->datentyp->schablone.eigenschaften, j);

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
                            knoten->datentyp->symbol,
                            eigenschaft->name);
                        return;
                    }

                    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(
                        knoten->datentyp->symbol->zone, eigenschaft->name, false);

                    if (!Symbol_Gültig(symbol))
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                            speicher,
                            semantik->diagnostik,
                            eigenschaft->ausdruck->spanne,
                            knoten->datentyp->symbol,
                            eigenschaft->name);

                        return;
                    }
                }
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_REIHE:
        {
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.min, NULL);
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.max, NULL);
        } break;

        case AST_KNOTEN_AUSDRUCK_UNGÜLTIG:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }
}
/* }}} */
/* anweisung analysieren {{{ */
w32 sem_anweisung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t*          semantik,
    SYN_knoten_t*   knoten,
    SEM_datentyp_t* ziel_typ)
{
    if (knoten == NULL)
    {
        return false;
    }

    w32              erg       = false;
    SYN_anweisung_t* anweisung = knoten->anweisung;

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            sem_ausdruck_analysieren(speicher, semantik, anweisung->ausdruck.ausdruck, NULL);
        } break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            g32 anzahl_anweisungen = bis_feld_anzahl(anweisung->block.anweisungen);
            for (g32 i = 0; i < anzahl_anweisungen; ++i)
            {
                Syn_Anweisung* syn_anweisung = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                erg = sem_anweisung_analysieren(speicher, semantik, syn_anweisung, ziel_typ) || erg;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            Syn_Deklaration* deklaration = anweisung->deklaration.deklaration;
            g32 anzahl_namen = bis_feld_anzahl(deklaration->deklaration->namen);
            for (g32 i = 0; i < anzahl_namen; ++i)
            {
                Syn_Ausdruck* name_knoten = bis_feld_zgr_element(deklaration->deklaration->namen, i);
                BIS_text_t name = SynAusdr_Text(name_knoten).wert;
                sem_deklaration_analysieren(speicher, semantik, name, deklaration);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t weiter_markierung = sem_markierung_neu(speicher, semantik, bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(speicher, semantik, bis_text("raus"));

            sem_ausdruck_analysieren(speicher, semantik, anweisung->solange.bedingung, Datentyp_Bool);

            SEM_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
            sem_zone_betreten(speicher, semantik, solange_zone);
            {
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->solange.rumpf, ziel_typ) && erg;
                bis_stapel_raus(&semantik->markierungen);
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            SEM_symbol_t* für_index_symbol = NULL;

            BIS_text_t weiter_markierung = sem_markierung_neu(speicher, semantik, bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(speicher, semantik, bis_text("raus"));

            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("für"), semantik->zone));
            {
                if (anweisung->für.index != NULL)
                {
                    if (anweisung->für.index->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_erwartet(
                            speicher, semantik->diagnostik, anweisung->für.index->spanne);
                    }
                    else
                    {
                        BIS_text_t für_index_symbol_name = anweisung->für.index->ausdruck->bezeichner.wert;
                        SEM_symbol_t für_index_sym = sem_symbol_datentyp(
                            speicher,
                            anweisung->für.index->spanne,
                            SYM_VARIABLE,
                            SYM_BEHANDELT,
                            für_index_symbol_name,
                            NULL);

                        für_index_symbol = sem_registrieren_symbol(
                                speicher, semantik, semantik->zone, für_index_symbol_name, &für_index_sym);

                        if (!für_index_symbol)
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, für_index_symbol_name);
                        }

                        anweisung->für.index->symbol = für_index_symbol;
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

                    für_index_symbol = sem_registrieren_symbol(
                        speicher, semantik, semantik->zone, für_index_sym.name, &für_index_sym);

                    if (!für_index_symbol)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, knoten->spanne, bis_text("it"));
                    }
                }

                sem_ausdruck_analysieren(speicher, semantik, anweisung->für.bedingung, Datentyp_Bool);
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->für.rumpf, ziel_typ) && erg;
                bis_stapel_raus(&semantik->markierungen);
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        {
            if (semantik->markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne);
                return false;
            }

            BIS_paar_text_t markierungen = *(BIS_paar_text_t*) bis_stapel_schauen(&semantik->markierungen);
            BIS_text_t weiter_markierung = markierungen.eins;
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
        {
            if (semantik->markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne);
                return false;
            }

            BIS_paar_text_t markierungen = *(BIS_paar_text_t*) bis_stapel_schauen(&semantik->markierungen);
            BIS_text_t raus_markierung = markierungen.zwei;
        } break;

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

            Syn_Ausdruck* ausdruck = anweisung->res.ausdruck;
            if (ausdruck != NULL)
            {
                sem_ausdruck_analysieren(speicher, semantik, ausdruck, ziel_typ);

                if (Ausdruck_Gültig(ausdruck)
                &&  ausdruck->datentyp != NULL
                &&  !sem_datentypen_kompatibel(ziel_typ, ausdruck->datentyp, false))
                {
                    SPF_spanne_t spanne = ausdruck->spanne;
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, spanne, ziel_typ, ausdruck->datentyp);
                }
            }

            erg = true;
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            Syn_Ausdruck* bedingung = anweisung->wenn.bedingung;
            sem_ausdruck_analysieren(speicher, semantik, bedingung, Datentyp_Bool);

            if (Ausdruck_Gültig(bedingung)
            &&  bedingung->datentyp != NULL
            &&  bedingung->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, knoten->spanne);
            }

            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text(""), semantik->zone));
            {
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.rumpf, ziel_typ);
            }
            sem_zone_verlassen(semantik);

            if (Anweisung_Gültig(anweisung->wenn.alternative))
            {
                // AUFGABE: zone betreten
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.alternative, ziel_typ) && erg;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            Syn_Ausdruck* ausdruck = anweisung->weiche.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, ausdruck, NULL);

            g32 anzahl_muster = bis_feld_anzahl(anweisung->weiche.muster);
            for (g32 i = 0; i < anzahl_muster; ++i)
            {
                SYN_muster_t* syn_muster = bis_feld_zgr_element(anweisung->weiche.muster, i);

                sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("muster"), semantik->zone));
                {
                    SEM_datentyp_t* muster_dt = NULL;
                    if (Ausdruck_Gültig(ausdruck) && Datentyp_Gültig(ausdruck->datentyp))
                    {
                        muster_dt = ausdruck->datentyp;
                    }

                    sem_muster_analysieren(speicher, semantik, syn_muster->muster, muster_dt);
                    erg = sem_anweisung_analysieren(speicher, semantik, syn_muster->anweisung, ziel_typ) && erg;
                }
                sem_zone_verlassen(semantik);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            Syn_Ausdruck* links = anweisung->zuweisung.links;
            Syn_Ausdruck* rechts = anweisung->zuweisung.rechts;

            sem_ausdruck_analysieren(speicher, semantik, links, NULL);
            SEM_datentyp_t* erwartet = NULL;

            if (Datentyp_Gültig(links->datentyp))
            {
                erwartet = links->datentyp;
                sem_datentyp_abschließen(speicher, semantik, erwartet->symbol, erwartet, false);
            }
            else
            {
                SPF_spanne_t spanne = links->spanne;
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                    speicher, semantik->diagnostik, spanne, anweisung->zuweisung.links);
            }

            sem_ausdruck_analysieren(speicher, semantik, rechts, erwartet);
            if (Datentyp_Gültig(rechts->datentyp))
            {
                sem_datentyp_abschließen(speicher, semantik, rechts->datentyp->symbol, rechts->datentyp, false);
            }
            else
            {
                SPF_spanne_t spanne = rechts->spanne;
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                    speicher, semantik->diagnostik, spanne, anweisung->zuweisung.rechts);
            }

            if (Datentyp_Gültig(links->datentyp)
            &&  Datentyp_Gültig(rechts->datentyp)
            &&  !sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false))
            {
                SPF_spanne_t spanne = rechts->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher,
                    semantik->diagnostik,
                    spanne,
                    links->datentyp,
                    rechts->datentyp);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            sem_anweisung_analysieren(speicher, semantik, anweisung->final.anweisung, ziel_typ);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            sem_ausdruck_analysieren(speicher, semantik, anweisung->ausgabe.ausdruck, NULL);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_anweisung(speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }

    return erg;
}
/* }}} */
void sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_datei_t datei = {0};

    if (!schöpfer->bs.DateiEinlesen(dateiname, &datei))
    {
        spf_diagnostik_melden_fehler_datei_einlesen(speicher, semantik->diagnostik, dateiname);
        return;
    }

    SPF_lexer_t* lexer = spf_lexer(speicher, dateiname, datei.inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

    SPF_syntax_t* syntax_neu = spf_syntax(schöpfer, dateiname, glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax_neu, 0);

    SEM_zone_t* global_neu = spf_sem_zone(speicher, bis_text("import"), semantik->system);
    SEM_t* semantik_neu = sem_neu(speicher, asb, semantik->system, global_neu);
    sem_starten(schöpfer, semantik_neu, false);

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
    // @ACHTUNG: an dieser stelle geht uns die vorher aktive zone verloren,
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
sem_markierung_neu(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t markierung)
{
    char erg[1024];
    g32 länge = snprintf(
        erg,
        sizeof(erg),
        "%.*s_%d",
        (int)markierung.größe,
        markierung.daten != NULL ? markierung.daten : "",
        semantik->markierung_index++);
    if (länge < 0)
    {
        länge = 0;
    }
    else if (länge >= (g32)sizeof(erg))
    {
        länge = (g32)sizeof(erg) - 1;
    }

    char* daten = speicher->Anfordern(speicher, (g64)länge + 1);
    bis_speicher_kopieren(daten, erg, länge + 1);

    return (BIS_text_t){ .daten = daten, .größe = länge, .länge = bis_text_länge(bis_text(daten)) };
}
