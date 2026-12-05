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

static SEM_datentyp_t*
sem_system_typ_suchen(SEM_zone_t* system, char* name)
{
    SEM_symbol_t* sym = spf_sem_zone_symbol_suchen(system, bis_text(name), false);
    return sym != NULL ? sym->datentyp : NULL;
}

static SEM_datentyp_t*
sem_typ_konkretisieren(SEM_t* semantik, SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return NULL;
    }

    if ((dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
    {
        if (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL)
        {
            return semantik->typen.g32;
        }
        if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
        {
            return semantik->typen.dez32;
        }
    }

    return dt;
}

static void
sem_basis_typen_laden(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* system)
{
    if (system != NULL && spf_sem_zone_symbol_suchen(system, bis_text("g32"), false) == NULL)
    {
        sem_system_zone_init(speicher, system);
    }

    semantik->typen.n8      = sem_system_typ_suchen(system, "n8");
    semantik->typen.n16     = sem_system_typ_suchen(system, "n16");
    semantik->typen.n32     = sem_system_typ_suchen(system, "n32");
    semantik->typen.n64     = sem_system_typ_suchen(system, "n64");
    semantik->typen.n128    = sem_system_typ_suchen(system, "n128");

    semantik->typen.g8      = sem_system_typ_suchen(system, "g8");
    semantik->typen.g16     = sem_system_typ_suchen(system, "g16");
    semantik->typen.g32     = sem_system_typ_suchen(system, "g32");
    semantik->typen.g64     = sem_system_typ_suchen(system, "g64");
    semantik->typen.g128    = sem_system_typ_suchen(system, "g128");

    semantik->typen.dez32   = sem_system_typ_suchen(system, "d32");
    semantik->typen.dez64   = sem_system_typ_suchen(system, "d64");

    semantik->typen.text     = sem_system_typ_suchen(system, "text");
    semantik->typen.bool_typ = sem_system_typ_suchen(system, "bool");
    semantik->typen.einheit  = sem_system_typ_suchen(system, "einheit");

    semantik->typen.ungültig = sem_datentyp_ungültig(speicher, NULL);

    semantik->typen.literal_ganzzahl = sem_datentyp(
        speicher,
        SPF_DATENTYP_ART_GANZE_ZAHL,
        4,
        true,
        SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_UNTYPISIERT);
    if (semantik->typen.g32 != NULL)
    {
        semantik->typen.literal_ganzzahl->symbol = semantik->typen.g32->symbol;
    }

    semantik->typen.literal_dezimalzahl = sem_datentyp(
        speicher,
        SPF_DATENTYP_ART_DEZIMAL_ZAHL,
        4,
        true,
        SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_UNTYPISIERT);
    if (semantik->typen.dez32 != NULL)
    {
        semantik->typen.literal_dezimalzahl->symbol = semantik->typen.dez32->symbol;
    }

    semantik->typen.symbol_wahr   = spf_sem_zone_symbol_suchen(system, bis_text(SCHLÜSSELWORT_WAHR), false);
    semantik->typen.symbol_unwahr = spf_sem_zone_symbol_suchen(system, bis_text(SCHLÜSSELWORT_UNWAHR), false);
    semantik->typen.symbol_nichts = spf_sem_zone_symbol_suchen(system, bis_text(SCHLÜSSELWORT_NICHTS), false);
}

static void
sem_routine_signatur_vorbereiten(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    if (symbol == NULL || symbol->datentyp == NULL || knoten == NULL)
    {
        return;
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT)
    {
        return;
    }

    Syn_Ausdruck* routine = SynDekl(knoten)->routine.ausdruck;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return;
    }

    if (symbol->zone == NULL)
    {
        symbol->zone = spf_sem_zone(speicher, symbol->name, semantik->global);
    }
    symbol->zone->über = semantik->global;

    BIS_feld_t parameter_liste = routine->ausdruck->routine.parameter;
    g32 anzahl_parameter = bis_feld_anzahl(parameter_liste);

    sem_zone_betreten(speicher, semantik, symbol->zone);
    for (g32 i = 0; i < anzahl_parameter; ++i)
    {
        Syn_Deklaration* p = bis_feld_zgr_element(parameter_liste, i);
        SEM_datentyp_t* p_dt = sem_spezifizierung_analysieren(
            speicher, semantik, SynDekl(p)->spezifizierung);

        if (!Datentyp_Gültig(p_dt))
        {
            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, p->spanne);
            p_dt = semantik->typen.ungültig;
        }
        else if (Symbol_Gültig(p_dt->symbol))
        {
            sem_datentyp_abschließen(speicher, semantik, p_dt->symbol, p_dt, false);
        }

        Syn_Ausdruck* p_init = p->deklaration->initialisierung;
        if (Ausdruck_Gültig(p_init))
        {
            sem_ausdruck_analysieren(speicher, semantik, p_init, p_dt);
            if (Datentyp_Gültig(p_dt) && Datentyp_Gültig(p_init->datentyp) &&
                !sem_datentypen_kompatibel(p_dt, p_init->datentyp, false))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, p_init->spanne, p_dt, p_init->datentyp);
            }
        }

        Syn_Ausdruck* name_knoten = bis_feld_zgr_element(p->deklaration->namen, 0);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;

        SEM_symbol_t parameter_symbol = sem_symbol_datentyp(
            speicher, p->spanne, SYM_VARIABLE, SYM_BEHANDELT, name, p_dt);
        SEM_symbol_t* p_sym = sem_registrieren_symbol(
            speicher, semantik, symbol->zone, parameter_symbol.name, &parameter_symbol);

        if (!p_sym)
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                speicher, semantik->diagnostik, p->spanne, parameter_symbol.name);
        }

        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.parameter, &p_dt);
        p->datentyp = p_dt;
        p->symbol = p_sym;
    }

    SEM_datentyp_t* rückgabe = semantik->typen.einheit;
    if (Spezifizierung_Gültig(SynAusdr_Routine(routine).rückgabe))
    {
        rückgabe = sem_spezifizierung_analysieren(speicher, semantik, SynAusdr_Routine(routine).rückgabe);
        if (rückgabe == NULL)
        {
            rückgabe = semantik->typen.ungültig;
        }
    }

    datentyp->routine.rückgabe = rückgabe;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    datentyp->ist_abgeschlossen = true;

    sem_zone_verlassen(semantik);
}

static void
sem_routine_signaturen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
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
        if (knoten == NULL || knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            continue;
        }

        SEM_symbol_t* symbol = knoten->deklaration->symbol;
        if (symbol != NULL)
        {
            sem_routine_signatur_vorbereiten(speicher, semantik, symbol, knoten);
        }
    }
}

SEM_t*
sem_neu(BIS_speicher_t* speicher, SYN_asb_t* asb, SEM_zone_t* system, SEM_zone_t* global)
{
    SEM_t* erg = speicher->Anfordern(speicher, sizeof(SEM_t));
    sem_init(speicher, erg, asb, system, global);
    return erg;
}

void
sem_init(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_asb_t* asb,
    SEM_zone_t* system,
    SEM_zone_t* global)
{
    semantik->asb = asb;
    semantik->system = system;
    semantik->global = global;
    semantik->zone = semantik->global;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->hauptmethode = NULL;
    semantik->markierung_index = 0;
    semantik->markierungen = bis_stapel(speicher, sizeof(BIS_paar_text_t));

    sem_basis_typen_laden(speicher, semantik, system);
}

void
sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode)
{
    // Pass 1: Importe
    sem_importe_registrieren(schöpfer, semantik);
    // Pass 2: Alle Top-Level-Deklarationen registrieren
    sem_deklarationen_registrieren(schöpfer->pspeicher, semantik);
    // Pass 2b: Routine-Signaturen vor Ruempfen aufloesen (Vorwaertsaufrufe & gegenseitige Rekursion)
    sem_routine_signaturen_analysieren(schöpfer->pspeicher, semantik);
    // Pass 3: Symbole & Ruempfe analysieren
    sem_symbole_analysieren(schöpfer->pspeicher, semantik, mit_hauptmethode);
    // Pass 4: Offene Datentypen abschliessen
    sem_datentypen_abschließen(schöpfer->pspeicher, semantik);

    if (mit_hauptmethode)
    {
        if (semantik->hauptmethode == NULL)
        {
            spf_diagnostik_melden_fehler_hauptmethode_fehlt(
                schöpfer->pspeicher, semantik->diagnostik, bis_text(SSS_HAUPTMETHODE));
            return;
        }

        sem_globale_anweisungen_der_hauptmethode_zuordnen(schöpfer->pspeicher, semantik);
    }
    else
    {
        sem_globale_anweisungen_analysieren(schöpfer->pspeicher, semantik);
    }
}

static void
sem_import_symbole_übernehmen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SPF_modul_t* modul)
{
    if (modul == NULL || modul->zone == NULL)
    {
        return;
    }

    g32 anzahl_symbole = bis_feld_anzahl(modul->zone->symbole);
    for (g32 i = 0; i < anzahl_symbole; ++i)
    {
        SEM_symbol_t* symbol = bis_feld_zgr_element(modul->zone->symbole, i);
        SEM_symbol_t* vorhanden = spf_sem_zone_symbol_suchen(semantik->zone, symbol->name, false);
        if (vorhanden != NULL)
        {
            w32 gleiches_symbol = (vorhanden == symbol) ||
                (vorhanden->art == symbol->art &&
                 vorhanden->datentyp == symbol->datentyp &&
                 vorhanden->zone == symbol->zone &&
                 vorhanden->knoten == symbol->knoten);
            if (gleiches_symbol)
            {
                // Idempotent bei mehrfachem Import desselben gecachten Moduls (Diamant)
                continue;
            }
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                speicher, semantik->diagnostik, symbol->spanne, symbol->name);
            continue;
        }

        sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol);
    }
}

void
sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    w32 wurzel_gepusht = spf_modul_wurzel_import_beginnen(
        schöpfer,
        semantik->asb != NULL ? semantik->asb->dateiname : bis_text(""));

    g32 anzahl_anweisungen = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_anweisungen; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            SPF_modul_t* modul = spf_modul_importieren(
                schöpfer,
                semantik,
                anweisung->anweisung->import.dateiname,
                anweisung->spanne);
            sem_import_symbole_übernehmen(schöpfer->pspeicher, semantik, modul);
        }
        else if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            Syn_Deklaration* deklaration = SynAnw_Dekl(anweisung).deklaration;
            if (deklaration == NULL || deklaration->art != AST_KNOTEN_DEKLARATION_IMPORT)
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

            SPF_modul_t* modul = spf_modul_importieren(
                schöpfer,
                semantik,
                dateiname,
                deklaration->spanne);
            if (modul == NULL || modul->zone == NULL)
            {
                continue;
            }

            SEM_symbol_t* symbol = sem_symbol_zone(
                schöpfer->pspeicher,
                deklaration->spanne,
                SYM_MODUL, SYM_BEHANDELT, name, modul->zone);

            deklaration->deklaration->symbol = symbol;

            if (!sem_registrieren_symbol(schöpfer->pspeicher, semantik, semantik->zone, symbol->name, symbol))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    schöpfer->pspeicher, semantik->diagnostik, deklaration->spanne, name);
            }
        }
    }

    if (wurzel_gepusht)
    {
        spf_modul_wurzel_import_beenden(schöpfer);
    }
}

void
sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik)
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
                    // INFO: bereits in sem_importe_registrieren behandelt
                } break;

                case AST_KNOTEN_DEKLARATION_VARIABLE:
                {
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_VARIABLE, SYM_UNBEHANDELT, name, NULL);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!Symbol_Gültig(reg))
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    name_knoten->symbol = reg;
                    deklaration->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = reg->datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_ROUTINE:
                {
                    BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
                    SEM_datentyp_t* datentyp = sem_datentyp_routine(speicher, parameter, NULL, dekl_knoten);
                    datentyp->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
                    datentyp->ist_abgeschlossen = false;

                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, name, datentyp);
                    symbol.zone = spf_sem_zone(speicher, name, semantik->global);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_SCHABLONE:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp_schablone(speicher, dekl_knoten);
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_OPTION:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp_option(speicher, NULL, dekl_knoten);
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                default:
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(
                        speicher, semantik->diagnostik, dekl_knoten->spanne, dekl_knoten);
                    continue;
                } break;
            }
        }
    }
}

void
sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, w32 mit_hauptmethode)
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
        if (knoten == NULL || knoten->deklaration == NULL)
        {
            continue;
        }

        g32 anzahl_namen = bis_feld_anzahl(knoten->deklaration->namen);
        for (g32 n = 0; n < anzahl_namen; ++n)
        {
            Syn_Ausdruck* name_knoten = bis_feld_zgr_element(knoten->deklaration->namen, n);
            SEM_symbol_t* symbol = name_knoten != NULL ? name_knoten->symbol : NULL;
            if (symbol == NULL)
            {
                symbol = knoten->deklaration->symbol;
            }
            if (symbol == NULL)
            {
                continue;
            }

            if (mit_hauptmethode &&
                symbol->art == SYM_ROUTINE &&
                bis_text_ist_gleich(symbol->name, bis_text(SSS_HAUPTMETHODE)))
            {
                semantik->hauptmethode = knoten;
            }

            sem_symbol_analysieren(speicher, semantik, symbol, knoten);
        }
    }
}

void
sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    if (symbol == NULL || knoten == NULL)
    {
        return;
    }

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
        if (datentyp != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, datentyp->symbol, datentyp, false);
        }
    }

    Syn_Ausdruck* init = SynDekl(knoten)->initialisierung;
    if (Ausdruck_Gültig(init))
    {
        sem_ausdruck_analysieren(speicher, semantik, init, datentyp);
        if (!Datentyp_Gültig(datentyp))
        {
            datentyp = sem_typ_konkretisieren(semantik, init->datentyp);
        }
        else if (Datentyp_Gültig(init->datentyp))
        {
            if (!sem_datentypen_kompatibel(datentyp, init->datentyp, false))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, init->spanne, datentyp, init->datentyp);
            }
        }
    }

    if (!Datentyp_Gültig(datentyp))
    {
        spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, knoten->spanne);
        datentyp = semantik->typen.ungültig;
    }

    symbol->datentyp = datentyp;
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
    sem_routine_signatur_vorbereiten(speicher, semantik, symbol, knoten);

    SEM_datentyp_t* datentyp = symbol->datentyp;
    Syn_Ausdruck* routine = SynDekl(knoten)->routine.ausdruck;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return;
    }

    SEM_zone_t* z = symbol->zone;
    if (z == NULL)
    {
        z = spf_sem_zone(speicher, symbol->name, semantik->zone);
        symbol->zone = z;
    }
    z->über = semantik->zone;

    sem_zone_betreten(speicher, semantik, z);
    {
        if (Anweisung_Gültig(routine->ausdruck->routine.rumpf))
        {
            SEM_datentyp_t* rückgabe = datentyp->routine.rückgabe != NULL
                ? datentyp->routine.rückgabe
                : semantik->typen.einheit;

            w32 erg = sem_anweisung_analysieren(
                speicher, semantik, routine->ausdruck->routine.rumpf, rückgabe);

            if (!erg && Datentyp_Gültig(rückgabe) && rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
            {
                SPF_spanne_t spanne = Spezifizierung_Gültig(routine->ausdruck->routine.rückgabe)
                    ? routine->ausdruck->routine.rückgabe->spanne
                    : knoten->spanne;
                spf_diagnostik_melden_fehler_rückgabe_fehlt(speicher, semantik->diagnostik, spanne);
            }
        }
    }
    sem_zone_verlassen(semantik);
}

void
sem_option_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* deklaration)
{
    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (datentyp == NULL || datentyp->ist_abgeschlossen)
    {
        return;
    }

    if (symbol->zone == NULL)
    {
        symbol->zone = spf_sem_zone(speicher, symbol->name, semantik->zone);
    }
    symbol->zone->über = semantik->zone;

    g64 max_payload = 0;
    g64 max_ausrichtung = 4;

    sem_zone_betreten(speicher, semantik, symbol->zone);
    {
        SYN_knoten_t* option = deklaration->deklaration->option.ausdruck;
        g32 anzahl_elemente = bis_feld_anzahl(option->ausdruck->option.eigenschaften);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            Syn_Deklaration* eigenschaft = bis_feld_zgr_element(option->ausdruck->option.eigenschaften, i);
            Syn_Ausdruck* name_knoten = bis_feld_zgr_element(eigenschaft->deklaration->namen, 0);
            if (name_knoten == NULL || name_knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                continue;
            }
            BIS_text_t name = name_knoten->ausdruck->bezeichner.wert;

            SEM_datentyp_t* payload_dt = semantik->typen.einheit;
            if (Spezifizierung_Gültig(eigenschaft->deklaration->spezifizierung))
            {
                payload_dt = sem_spezifizierung_analysieren(
                    speicher, semantik, eigenschaft->deklaration->spezifizierung);
                if (payload_dt != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, payload_dt->symbol, payload_dt, false);
                }
            }

            if (Ausdruck_Gültig(eigenschaft->deklaration->initialisierung))
            {
                sem_ausdruck_analysieren(
                    speicher, semantik, eigenschaft->deklaration->initialisierung,
                    payload_dt->art == SPF_DATENTYP_ART_EINHEIT ? semantik->typen.g32 : payload_dt);
            }

            if (!sem_datentyp_option_eigenschaft_hinzufügen(speicher, datentyp, payload_dt, name))
            {
                spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                    speicher, semantik->diagnostik, eigenschaft->spanne, name);
                continue;
            }

            SEM_symbol_t var_sym = sem_symbol_datentyp(
                speicher, eigenschaft->spanne, SYM_KONSTANTE, SYM_BEHANDELT, name, datentyp);
            SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, symbol->zone, name, &var_sym);
            eigenschaft->symbol = reg;
            eigenschaft->datentyp = datentyp;

            if (payload_dt != NULL)
            {
                if (payload_dt->größe > max_payload)
                {
                    max_payload = payload_dt->größe;
                }
                if (payload_dt->ausrichtung > max_ausrichtung)
                {
                    max_ausrichtung = payload_dt->ausrichtung;
                }
            }
        }
    }
    sem_zone_verlassen(semantik);

    g64 payload_versatz = sem_datentyp_ausrichten(4, max_ausrichtung);
    datentyp->ausrichtung = max_ausrichtung;
    datentyp->größe = max_payload > 0
        ? sem_datentyp_ausrichten(payload_versatz + max_payload, max_ausrichtung)
        : 4;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    datentyp->ist_abgeschlossen = true;
}

void
sem_schablone_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten,
    w32 zirkularität_ignorieren)
{
    if (symbol == NULL || knoten == NULL)
    {
        return;
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (datentyp == NULL)
    {
        return;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT
    ||  (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG && zirkularität_ignorieren))
    {
        return;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }

    datentyp->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;

    g64 versatz = 0;
    g64 max_ausrichtung = 1;

    if (symbol->zone == NULL)
    {
        symbol->zone = spf_sem_zone(speicher, symbol->name, semantik->zone);
    }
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

                SEM_datentyp_t* feld_dt = eigenschaft->datentyp != NULL
                    ? eigenschaft->datentyp
                    : semantik->typen.ungültig;

                g64 feld_ausrichtung = feld_dt->ausrichtung > 0 ? feld_dt->ausrichtung : 1;
                if (feld_ausrichtung > max_ausrichtung)
                {
                    max_ausrichtung = feld_ausrichtung;
                }
                versatz = sem_datentyp_ausrichten(versatz, feld_ausrichtung);

                if (!sem_datentyp_schablone_eigenschaft_hinzufügen(
                        speicher, datentyp, feld_dt, versatz, name))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                        speicher, semantik->diagnostik, eigenschaft->spanne, name);
                    continue;
                }

                versatz += feld_dt->größe;
            }
        }
    }
    sem_zone_verlassen(semantik);

    datentyp->ausrichtung = max_ausrichtung;
    datentyp->größe = sem_datentyp_ausrichten(versatz, max_ausrichtung);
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
    if (muster == NULL)
    {
        return;
    }

    switch (muster->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        case AST_KNOTEN_AUSDRUCK_TEXT:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        case AST_KNOTEN_AUSDRUCK_REIHE:
        {
            sem_ausdruck_analysieren(speicher, semantik, muster, datentyp);
            if (Datentyp_Gültig(datentyp) && Datentyp_Gültig(muster->datentyp) &&
                !sem_datentypen_kompatibel(datentyp, muster->datentyp, false))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, muster->spanne, datentyp, muster->datentyp);
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = muster->ausdruck->bezeichner.wert;
            // Pruefen, ob es eine bekannte Variante der Option ist
            if (datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_OPTION &&
                datentyp->symbol != NULL && datentyp->symbol->zone != NULL)
            {
                SEM_symbol_t* variante = spf_sem_zone_symbol_suchen(datentyp->symbol->zone, name, false);
                if (variante != NULL)
                {
                    muster->datentyp = datentyp;
                    muster->symbol = variante;
                    break;
                }
            }

            SEM_symbol_t symbol = sem_symbol_datentyp(
                speicher, muster->spanne, SYM_VARIABLE, SYM_BEHANDELT, name, datentyp);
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
            if (datentyp == NULL || datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_kompositum_ohne_schablone(
                    speicher, semantik->diagnostik, muster->spanne, datentyp, muster);
                return;
            }

            SEM_datentyp_t* schablone = datentyp;
            SYN_knoten_t* kompositum = muster;

            g32 anzahl_eigenschaften = bis_feld_anzahl(kompositum->ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* kompositum_eigenschaft =
                    bis_feld_zgr_element(kompositum->ausdruck->kompositum.eigenschaften, i);
                w32 eigenschaft_gefunden = false;

                g32 schablone_anzahl_eigenschaften = bis_feld_anzahl(schablone->schablone.eigenschaften);
                for (g32 j = 0; j < schablone_anzahl_eigenschaften; ++j)
                {
                    SEM_datentyp_schablone_eigenschaft_t* schablone_eigenschaft =
                        bis_feld_zgr_element(schablone->schablone.eigenschaften, j);
                    if (bis_text_ist_gleich(kompositum_eigenschaft->name, schablone_eigenschaft->name))
                    {
                        SEM_symbol_t symbol = sem_symbol_datentyp(
                            speicher,
                            kompositum_eigenschaft->spanne,
                            SYM_VARIABLE,
                            SYM_BEHANDELT,
                            kompositum_eigenschaft->name,
                            schablone_eigenschaft->datentyp);

                        SEM_symbol_t* symbol_zgr = sem_registrieren_symbol(
                            speicher, semantik, semantik->zone, symbol.name, &symbol);
                        if (!symbol_zgr)
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                                speicher, semantik->diagnostik, kompositum_eigenschaft->spanne, kompositum_eigenschaft->name);
                        }

                        sem_ausdruck_analysieren(
                            speicher, semantik, kompositum_eigenschaft->ausdruck, schablone_eigenschaft->datentyp);

                        if (Datentyp_Gültig(kompositum_eigenschaft->ausdruck->datentyp) &&
                            !sem_datentypen_kompatibel(
                                schablone_eigenschaft->datentyp,
                                kompositum_eigenschaft->ausdruck->datentyp,
                                false))
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                                speicher,
                                semantik->diagnostik,
                                kompositum_eigenschaft->ausdruck->spanne,
                                schablone_eigenschaft->datentyp,
                                kompositum_eigenschaft->ausdruck->datentyp);
                        }

                        eigenschaft_gefunden = true;
                        kompositum_eigenschaft->ausdruck->symbol = symbol_zgr;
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

            SEM_datentyp_t* dt_init = NULL;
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

            if (dt_spez != NULL && dt_init != NULL && !sem_datentypen_kompatibel(dt_spez, dt_init, false))
            {
                SPF_spanne_t spanne = deklaration->initialisierung->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, spanne, dt_spez, dt_init);
            }

            SEM_datentyp_t* datentyp = dt_spez != NULL
                ? dt_spez
                : sem_typ_konkretisieren(semantik, dt_init);

            if (!Datentyp_Gültig(datentyp))
            {
                datentyp = semantik->typen.ungültig;
            }

            SEM_symbol_t sym = sem_symbol_datentyp(
                speicher, knoten->spanne, SYM_VARIABLE, SYM_BEHANDELT, name, datentyp);

            SEM_symbol_t* sym_zgr = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
            if (!sym_zgr)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, knoten->spanne, name);
            }

            knoten->symbol = sym_zgr;
            knoten->datentyp = datentyp;
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        {
            SEM_datentyp_t* datentyp = sem_datentyp_schablone(speicher, knoten);
            SEM_symbol_t sym = sem_symbol_datentyp(
                speicher, knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
            SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &sym);
            if (reg == NULL)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, knoten->spanne, name);
                break;
            }
            datentyp->symbol = reg;
            knoten->symbol = reg;
            knoten->datentyp = datentyp;
            sem_schablone_analysieren(speicher, semantik, reg, knoten, false);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }
}

SEM_datentyp_t*
sem_spezifizierung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return semantik->typen.ungültig;
    }

    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;
    switch (knoten->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            BIS_text_t name = spezifizierung->bezeichner.name;
            SEM_symbol_t* symbol = sem_bezeichner_analysieren(speicher, semantik, name);

            if (symbol == NULL || symbol->art != SYM_DATENTYP || symbol->datentyp == NULL)
            {
                spf_diagnostik_melden_fehler_unbekannter_datentyp(
                    speicher, semantik->diagnostik, knoten->spanne, name);
                return semantik->typen.ungültig;
            }

            return symbol->datentyp;
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            SYN_spezifizierung_t* feld = spezifizierung;
            SEM_datentyp_t* basis_datentyp = sem_spezifizierung_analysieren(speicher, semantik, feld->feld.basis);
            SEM_datentyp_t* index_datentyp = NULL;
            g64 feste_anzahl = -1;

            if (Ausdruck_Gültig(feld->feld.index))
            {
                sem_ausdruck_analysieren(speicher, semantik, feld->feld.index, semantik->typen.g64);
                if (Datentyp_Gültig(feld->feld.index->datentyp))
                {
                    index_datentyp = feld->feld.index->datentyp;
                    if (!sem_datentyp_ist_ganzzahl(index_datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, feld->feld.index->spanne);
                    }
                }
                if (feld->feld.index->art == AST_KNOTEN_AUSDRUCK_GANZZAHL)
                {
                    feste_anzahl = feld->feld.index->ausdruck->ganzzahl.wert;
                }
            }

            SEM_datentyp_t* erg = sem_datentyp_feld(speicher, basis_datentyp, index_datentyp);
            if (erg != NULL && feste_anzahl >= 0)
            {
                erg->feld.anzahl = feste_anzahl;
                if (basis_datentyp != NULL)
                {
                    erg->ausrichtung = basis_datentyp->ausrichtung;
                    erg->größe = feste_anzahl * basis_datentyp->größe;
                }
            }
            return erg;
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            SEM_datentyp_t* basis_datentyp =
                sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->zeiger.basis);
            return sem_datentyp_zeiger(speicher, basis_datentyp);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            SEM_datentyp_t* rückgabe = semantik->typen.einheit;

            BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
            g32 anzahl_parameter = bis_feld_anzahl(spezifizierung->routine.parameter);
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SYN_knoten_t* param = bis_feld_zgr_element(spezifizierung->routine.parameter, i);
                SEM_datentyp_t* param_datentyp = sem_spezifizierung_analysieren(speicher, semantik, param);
                if (param_datentyp == NULL)
                {
                    param_datentyp = semantik->typen.ungültig;
                }
                bis_feld_zgr_hinzufügen(speicher, &parameter, &param_datentyp);
            }

            if (Spezifizierung_Gültig(spezifizierung->routine.rückgabe))
            {
                rückgabe = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->routine.rückgabe);
            }

            return sem_datentyp_routine(speicher, parameter, rückgabe, NULL);
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_spezifizierung(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }

    return semantik->typen.ungültig;
}

SEM_symbol_t*
sem_bezeichner_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t bezeichner)
{
    SEM_symbol_t* erg = spf_sem_zone_symbol_suchen(semantik->zone, bezeichner, true);
    if (erg != NULL && erg->status == SYM_UNBEHANDELT && erg->knoten != NULL)
    {
        // On-Demand-Aufloesung fuer Vorwaertsreferenzen (Variablen, Schablonen, Optionen)
        if (erg->art == SYM_VARIABLE || erg->art == SYM_DATENTYP)
        {
            SEM_zone_t* gesicherte_zone = semantik->zone;
            semantik->zone = semantik->global;
            sem_symbol_analysieren(speicher, semantik, erg, erg->knoten);
            semantik->zone = gesicherte_zone;
        }
    }
    return erg;
}

void
sem_datentypen_abschließen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_symbole = bis_feld_anzahl(semantik->global->symbole);
    for (g32 i = 0; i < anzahl_symbole; ++i)
    {
        SEM_symbol_t* sym = bis_feld_zgr_element(semantik->global->symbole, i);
        if (sym->datentyp != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, sym, sym->datentyp, false);
        }
    }
}

void
sem_datentyp_abschließen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SEM_datentyp_t* datentyp,
    w32 basis_eines_zeigers)
{
    if (datentyp == NULL)
    {
        return;
    }

    if (symbol != NULL && symbol->art == SYM_MODUL)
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
            SEM_symbol_t* typ_sym = datentyp->symbol != NULL ? datentyp->symbol : symbol;
            sem_schablone_analysieren(speicher, semantik, typ_sym, datentyp->deklaration, basis_eines_zeigers);
        } break;

        case SPF_DATENTYP_ART_OPTION:
        {
            SEM_symbol_t* typ_sym = datentyp->symbol != NULL ? datentyp->symbol : symbol;
            sem_option_analysieren(speicher, semantik, typ_sym, datentyp->deklaration);
        } break;

        case SPF_DATENTYP_ART_FELD:
        {
            if (datentyp->feld.basis != NULL)
            {
                sem_datentyp_abschließen(speicher, semantik, datentyp->feld.basis->symbol, datentyp->feld.basis, false);
            }
            datentyp->ist_abgeschlossen = true;
        } break;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            SEM_datentyp_t* basis = datentyp->zeiger.basis;
            if (basis != NULL)
            {
                sem_datentyp_abschließen(speicher, semantik, basis->symbol, basis, true);
            }
            datentyp->ist_abgeschlossen = true;
        } break;

        default:
            break;
    }
}

static w32
sem_ist_lwert(SYN_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return false;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return knoten->symbol != NULL && knoten->symbol->art == SYM_VARIABLE;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || knoten->art == AST_KNOTEN_AUSDRUCK_INDEX)
    {
        return true;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_UNÄR &&
        knoten->ausdruck != NULL &&
        knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
    {
        return true;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        return sem_ist_lwert(knoten->ausdruck->klammer.ausdruck);
    }

    return false;
}

static SEM_datentyp_t*
sem_binär_ergebnis_typ(SEM_t* semantik, SEM_datentyp_t* links, SEM_datentyp_t* rechts)
{
    if (links == NULL || rechts == NULL)
    {
        return semantik->typen.ungültig;
    }

    if (links->art == SPF_DATENTYP_ART_UNGÜLTIG || rechts->art == SPF_DATENTYP_ART_UNGÜLTIG)
    {
        return semantik->typen.ungültig;
    }

    w32 links_untyp = (links->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;
    w32 rechts_untyp = (rechts->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;

    if (links_untyp && !rechts_untyp)
    {
        return rechts;
    }
    if (rechts_untyp && !links_untyp)
    {
        return links;
    }

    if (links->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL || rechts->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
    {
        if (links->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && rechts->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
        {
            return links->größe >= rechts->größe ? links : rechts;
        }
        return links->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ? links : rechts;
    }

    return links->größe >= rechts->größe ? links : rechts;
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
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            knoten->datentyp = (erwarteter_datentyp != NULL && erwarteter_datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
                ? erwarteter_datentyp
                : semantik->typen.literal_dezimalzahl;
            knoten->symbol = knoten->datentyp != NULL ? knoten->datentyp->symbol : NULL;
            knoten->wert = bis_wert_d32(speicher, ausdruck->dezimalzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            if (erwarteter_datentyp != NULL &&
                (erwarteter_datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL ||
                 erwarteter_datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL))
            {
                knoten->datentyp = erwarteter_datentyp;
            }
            else
            {
                knoten->datentyp = semantik->typen.literal_ganzzahl;
            }
            knoten->symbol = knoten->datentyp != NULL ? knoten->datentyp->symbol : NULL;
            knoten->wert = bis_wert_g32(speicher, ausdruck->ganzzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL;
            knoten->datentyp = semantik->typen.text;
            knoten->symbol = semantik->typen.text != NULL ? semantik->typen.text->symbol : NULL;
            knoten->wert = bis_wert_text(speicher, ausdruck->text.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            Syn_Ausdruck* innen = ausdruck->klammer.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, innen, erwarteter_datentyp);
            if (innen != NULL)
            {
                knoten->datentyp = innen->datentyp;
                knoten->symbol   = innen->symbol;
                knoten->merkmale = innen->merkmale;
                knoten->wert     = innen->wert;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            SEM_symbol_t* symbol = sem_bezeichner_analysieren(speicher, semantik, ausdruck->bezeichner.wert);
            if (!Symbol_Gültig(symbol))
            {
                spf_diagnostik_melden_fehler_unbekannter_bezeichner(
                    speicher, semantik->diagnostik, knoten->spanne, ausdruck->bezeichner.wert);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            g32 merkmale = 0;
            if (symbol->datentyp != NULL && sem_datentyp_ist_arithmetisch(symbol->datentyp))
            {
                merkmale = SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }

            knoten->merkmale = merkmale;
            knoten->datentyp = symbol->datentyp;
            knoten->symbol   = symbol;
        } break;

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            Syn_Ausdruck* basis = ausdruck->index.basis;
            Syn_Ausdruck* index = ausdruck->index.index;
            sem_ausdruck_analysieren(speicher, semantik, basis, NULL);
            sem_ausdruck_analysieren(speicher, semantik, index, semantik->typen.g64);

            if (Datentyp_Gültig(index->datentyp) && !sem_datentyp_ist_ganzzahl(index->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, index->spanne);
            }

            if (Datentyp_Gültig(basis->datentyp))
            {
                if (basis->datentyp->art == SPF_DATENTYP_ART_FELD)
                {
                    knoten->datentyp = basis->datentyp->feld.basis;
                }
                else
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, basis->spanne, semantik->typen.ungültig, basis->datentyp);
                    knoten->datentyp = semantik->typen.ungültig;
                }
            }
            else
            {
                knoten->datentyp = semantik->typen.ungültig;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            Syn_Ausdruck* operand = ausdruck->unär.ausdruck;
            SEM_datentyp_t* erw = (ausdruck->unär.op == AST_AUSDRUCK_UNÄR_NEGIERUNG)
                ? semantik->typen.bool_typ
                : erwarteter_datentyp;
            sem_ausdruck_analysieren(speicher, semantik, operand, erw);

            if (!Datentyp_Gültig(operand->datentyp))
            {
                knoten->datentyp = semantik->typen.ungültig;
                break;
            }

            switch (ausdruck->unär.op)
            {
                case AST_AUSDRUCK_UNÄR_MINUS:
                {
                    if (!sem_datentyp_ist_arithmetisch(operand->datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, operand->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                    }
                    else
                    {
                        knoten->datentyp = operand->datentyp;
                        knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
                    }
                } break;

                case AST_AUSDRUCK_UNÄR_NEGIERUNG:
                {
                    if (operand->datentyp->art != SPF_DATENTYP_ART_BOOL)
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, operand->spanne, semantik->typen.bool_typ, operand->datentyp);
                    }
                    knoten->datentyp = semantik->typen.bool_typ;
                } break;

                case AST_AUSDRUCK_UNÄR_INVERTIERUNG:
                {
                    if (!sem_datentyp_ist_ganzzahl(operand->datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, operand->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                    }
                    else
                    {
                        knoten->datentyp = operand->datentyp;
                    }
                } break;

                case AST_AUSDRUCK_UNÄR_ADRESSE:
                {
                    if (!sem_ist_lwert(operand))
                    {
                        spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                            speicher, semantik->diagnostik, operand->spanne, operand);
                        knoten->datentyp = semantik->typen.ungültig;
                    }
                    else
                    {
                        knoten->datentyp = sem_datentyp_zeiger(speicher, operand->datentyp);
                    }
                } break;

                case AST_AUSDRUCK_UNÄR_DEREF:
                {
                    if (operand->datentyp->art != SPF_DATENTYP_ART_ZEIGER || operand->datentyp->zeiger.basis == NULL)
                    {
                        spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                            speicher, semantik->diagnostik, operand->spanne, operand);
                        knoten->datentyp = semantik->typen.ungültig;
                    }
                    else
                    {
                        knoten->datentyp = operand->datentyp->zeiger.basis;
                    }
                } break;

                default:
                {
                    knoten->datentyp = semantik->typen.ungültig;
                } break;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            Syn_Ausdruck* links = ausdruck->binär.links;
            Syn_Ausdruck* rechts = ausdruck->binär.rechts;

            if (ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LUND ||
                ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LODER)
            {
                sem_ausdruck_analysieren(speicher, semantik, links, semantik->typen.bool_typ);
                sem_ausdruck_analysieren(speicher, semantik, rechts, semantik->typen.bool_typ);

                if (Datentyp_Gültig(links->datentyp) && links->datentyp->art != SPF_DATENTYP_ART_BOOL)
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, links->spanne, semantik->typen.bool_typ, links->datentyp);
                }
                if (Datentyp_Gültig(rechts->datentyp) && rechts->datentyp->art != SPF_DATENTYP_ART_BOOL)
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, rechts->spanne, semantik->typen.bool_typ, rechts->datentyp);
                }

                knoten->datentyp = semantik->typen.bool_typ;
                break;
            }

            sem_ausdruck_analysieren(speicher, semantik, links, NULL);
            sem_ausdruck_analysieren(speicher, semantik, rechts, NULL);

            if (!Datentyp_Gültig(links->datentyp) || !Datentyp_Gültig(rechts->datentyp))
            {
                knoten->datentyp = semantik->typen.ungültig;
                break;
            }

            if ((ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_ADDITION &&
                 ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_MODULO) ||
                (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS &&
                 ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS))
            {
                w32 nur_ganzzahl = (ausdruck->binär.op == AST_AUSDRUCK_BINÄR_MODULO ||
                                    ausdruck->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS ||
                                    ausdruck->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS);

                if (nur_ganzzahl)
                {
                    if (!sem_datentyp_ist_ganzzahl(links->datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, links->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                    if (!sem_datentyp_ist_ganzzahl(rechts->datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, rechts->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                }
                else
                {
                    if (!sem_datentyp_ist_arithmetisch(links->datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, links->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                    if (!sem_datentyp_ist_arithmetisch(rechts->datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, rechts->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                }

                if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false) &&
                    !sem_datentypen_kompatibel(rechts->datentyp, links->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, knoten->spanne, links->datentyp, rechts->datentyp);
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }

                knoten->datentyp = sem_binär_ergebnis_typ(semantik, links->datentyp, rechts->datentyp);
                knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }
            else if (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_GLEICH &&
                     ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH)
            {
                if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false) &&
                    !sem_datentypen_kompatibel(rechts->datentyp, links->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, knoten->spanne, links->datentyp, rechts->datentyp);
                }

                knoten->datentyp = semantik->typen.bool_typ;
            }
            else
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(
                    speicher, semantik->diagnostik, knoten->spanne, knoten);
                knoten->datentyp = semantik->typen.ungültig;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            Syn_Ausdruck* basis = ausdruck->aufruf.basis;
            sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

            if (!Datentyp_Gültig(basis->datentyp) || basis->datentyp->art != SPF_DATENTYP_ART_ROUTINE)
            {
                if (basis->datentyp == NULL || basis->datentyp->art != SPF_DATENTYP_ART_UNGÜLTIG)
                {
                    spf_diagnostik_melden_fehler_unbekannter_ausdruck(
                        speicher, semantik->diagnostik, knoten->spanne, knoten);
                }
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            g32 anzahl_parameter = bis_feld_anzahl(basis->datentyp->routine.parameter);
            g32 anzahl_argumente = bis_feld_anzahl(ausdruck->aufruf.argumente);

            if (anzahl_parameter != anzahl_argumente)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(
                    speicher, semantik->diagnostik, knoten->spanne, knoten);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SEM_datentyp_t* parameter = *(SEM_datentyp_t**)bis_feld_zgr_element(basis->datentyp->routine.parameter, i);
                SYN_knoten_t* argument = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
                sem_ausdruck_analysieren(speicher, semantik, argument, parameter);

                if (Datentyp_Gültig(parameter) && Datentyp_Gültig(argument->datentyp) &&
                    !sem_datentypen_kompatibel(parameter, argument->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, argument->spanne, parameter, argument->datentyp);
                }
            }

            SEM_datentyp_t* rückgabe = basis->datentyp->routine.rückgabe;
            if (rückgabe == NULL)
            {
                rückgabe = semantik->typen.einheit;
                basis->datentyp->routine.rückgabe = rückgabe;
            }

            knoten->datentyp = rückgabe;
        } break;

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            Syn_Ausdruck* basis = ausdruck->eigenschaft.basis;
            Syn_Ausdruck* eigenschaft = ausdruck->eigenschaft.eigenschaft;

            sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

            if (eigenschaft == NULL || eigenschaft->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                spf_diagnostik_melden_fehler_bezeichner_erwartet(
                    speicher, semantik->diagnostik, eigenschaft != NULL ? eigenschaft->spanne : knoten->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            BIS_text_t name = eigenschaft->ausdruck->bezeichner.wert;

            // Modulzugriff: Mod/Symbol
            if (basis->symbol != NULL && basis->symbol->art == SYM_MODUL)
            {
                SEM_symbol_t* mod_sym = spf_sem_zone_symbol_suchen(basis->symbol->zone, name, false);
                if (!Symbol_Gültig(mod_sym))
                {
                    spf_diagnostik_melden_fehler_unbekannter_bezeichner(
                        speicher, semantik->diagnostik, eigenschaft->spanne, name);
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                eigenschaft->symbol = mod_sym;
                eigenschaft->datentyp = mod_sym->datentyp;
                knoten->symbol = mod_sym;
                knoten->datentyp = mod_sym->datentyp;
                break;
            }

            if (!Datentyp_Gültig(basis->datentyp))
            {
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            sem_datentyp_abschließen(speicher, semantik, basis->datentyp->symbol, basis->datentyp, false);

            SEM_zone_t* feld_zone = (basis->datentyp->symbol != NULL) ? basis->datentyp->symbol->zone : NULL;
            SEM_symbol_t* feld_sym = (feld_zone != NULL)
                ? spf_sem_zone_symbol_suchen(feld_zone, name, false)
                : NULL;

            if (!Symbol_Gültig(feld_sym))
            {
                spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                    speicher, semantik->diagnostik, eigenschaft->spanne, basis->datentyp->symbol, name);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            eigenschaft->symbol = feld_sym;
            eigenschaft->datentyp = feld_sym->datentyp;
            knoten->symbol = feld_sym;
            knoten->datentyp = feld_sym->datentyp;
        } break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            SEM_datentyp_t* ziel_dt = NULL;

            if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung))
            {
                ziel_dt = sem_spezifizierung_analysieren(speicher, semantik, ausdruck->kompositum.spezifizierung);
                if (ziel_dt != NULL && ziel_dt->symbol != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, ziel_dt->symbol, ziel_dt, false);
                }

                if (Datentyp_Gültig(erwarteter_datentyp) && Datentyp_Gültig(ziel_dt) &&
                    !sem_datentypen_kompatibel(erwarteter_datentyp, ziel_dt, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, knoten->spanne, erwarteter_datentyp, ziel_dt);
                }
            }
            else if (Datentyp_Gültig(erwarteter_datentyp))
            {
                ziel_dt = erwarteter_datentyp;
                if (ziel_dt->symbol != NULL)
                {
                    sem_datentyp_abschließen(speicher, semantik, ziel_dt->symbol, ziel_dt, false);
                }
            }

            // Anonymes Kompositum (kein Zieltyp bekannt)
            if (ziel_dt == NULL)
            {
                SEM_datentyp_t* anon = sem_datentyp_schablone(speicher, NULL);
                anon->merkmale |= SPF_DATENTYP_MERKMAL_ANONYM;

                SEM_zone_t* z = spf_sem_zone(speicher, bis_text("<anonymes kompositum>"), semantik->zone);
                SEM_symbol_t* sym = sem_symbol_zone(speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, z->name, z);
                sym->datentyp = anon;
                anon->symbol = sym;

                g64 versatz = 0;
                g64 max_ausr = 1;
                g32 anzahl = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);

                for (g32 i = 0; i < anzahl; ++i)
                {
                    SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
                    if (!e->ist_benamt)
                    {
                        spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(
                            speicher, semantik->diagnostik, e->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }

                    sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, NULL);
                    SEM_datentyp_t* e_dt = sem_typ_konkretisieren(semantik, e->ausdruck->datentyp);
                    if (!Datentyp_Gültig(e_dt))
                    {
                        spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, e->spanne);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }

                    g64 ausr = e_dt->ausrichtung > 0 ? e_dt->ausrichtung : 1;
                    if (ausr > max_ausr) max_ausr = ausr;
                    versatz = sem_datentyp_ausrichten(versatz, ausr);

                    if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, anon, e_dt, versatz, e->name))
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                            speicher, semantik->diagnostik, e->spanne, e->name);
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }

                    SEM_symbol_t f_sym = sem_symbol_datentyp(speicher, e->spanne, SYM_VARIABLE, SYM_BEHANDELT, e->name, e_dt);
                    e->ausdruck->symbol = sem_registrieren_symbol(speicher, semantik, z, e->name, &f_sym);
                    versatz += e_dt->größe;
                }

                anon->ausrichtung = max_ausr;
                anon->größe = sem_datentyp_ausrichten(versatz, max_ausr);
                anon->status = SPF_DATENTYP_STATUS_BEHANDELT;
                anon->ist_abgeschlossen = true;

                knoten->datentyp = anon;
                knoten->symbol = sym;
                break;
            }

            knoten->datentyp = ziel_dt;
            if (!Datentyp_Gültig(ziel_dt))
            {
                break;
            }

            if (ausdruck->kompositum.ist_benamt && ziel_dt->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_benamte_eigenschaft(speicher, semantik->diagnostik, knoten->spanne);
                return;
            }

            g32 anzahl = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
            BIS_tabelle_t* gesehene_felder = bis_tabelle_erstellen(speicher);
            bis_tabelle_init(speicher, gesehene_felder, 16);

            for (g32 i = 0; i < anzahl; ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);

                if (ausdruck->kompositum.ist_benamt && !e->ist_benamt)
                {
                    spf_diagnostik_melden_fehler_alle_benamt(speicher, semantik->diagnostik, e->ausdruck->spanne);
                    return;
                }

                if (e->ist_benamt)
                {
                    if (bis_tabelle_enthält(gesehene_felder, e->name))
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                            speicher, semantik->diagnostik, e->spanne, e->name);
                        continue;
                    }
                    bis_tabelle_setzen(speicher, gesehene_felder, e->name, e);

                    SEM_symbol_t* feld_sym = (ziel_dt->symbol != NULL && ziel_dt->symbol->zone != NULL)
                        ? spf_sem_zone_symbol_suchen(ziel_dt->symbol->zone, e->name, false)
                        : NULL;

                    if (!Symbol_Gültig(feld_sym))
                    {
                        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                            speicher, semantik->diagnostik, e->spanne, ziel_dt->symbol, e->name);
                        continue;
                    }

                    sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, feld_sym->datentyp);
                    if (Datentyp_Gültig(feld_sym->datentyp) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                        !sem_datentypen_kompatibel(feld_sym->datentyp, e->ausdruck->datentyp, false))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, e->ausdruck->spanne, feld_sym->datentyp, e->ausdruck->datentyp);
                    }
                }
                else
                {
                    SEM_datentyp_t* erw_feld = NULL;
                    if (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE &&
                        i < bis_feld_anzahl(ziel_dt->schablone.eigenschaften))
                    {
                        SEM_datentyp_schablone_eigenschaft_t* se =
                            bis_feld_zgr_element(ziel_dt->schablone.eigenschaften, i);
                        erw_feld = se->datentyp;
                    }
                    else if (ziel_dt->art == SPF_DATENTYP_ART_FELD)
                    {
                        erw_feld = ziel_dt->feld.basis;
                    }

                    sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, erw_feld);
                    if (Datentyp_Gültig(erw_feld) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                        !sem_datentypen_kompatibel(erw_feld, e->ausdruck->datentyp, false))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, e->ausdruck->spanne, erw_feld, e->ausdruck->datentyp);
                    }
                }
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_REIHE:
        {
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.min, semantik->typen.g32);
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->reihe.max, semantik->typen.g32);

            if (Datentyp_Gültig(ausdruck->reihe.min->datentyp) &&
                !sem_datentyp_ist_ganzzahl(ausdruck->reihe.min->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, ausdruck->reihe.min->spanne);
            }
            if (Datentyp_Gültig(ausdruck->reihe.max->datentyp) &&
                !sem_datentyp_ist_ganzzahl(ausdruck->reihe.max->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, ausdruck->reihe.max->spanne);
            }

            knoten->datentyp = semantik->typen.g32;
        } break;

        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        {
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->ausführen.ausdruck, erwarteter_datentyp);
            if (ausdruck->ausführen.ausdruck != NULL)
            {
                knoten->datentyp = ausdruck->ausführen.ausdruck->datentyp;
            }
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
            knoten->datentyp = semantik->typen.ungültig;
        } break;
    }
}
/* }}} */

/* anweisung analysieren {{{ */
w32
sem_anweisung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* ziel_typ)
{
    if (knoten == NULL)
    {
        return false;
    }

    w32 erg = false;
    SYN_anweisung_t* anweisung = knoten->anweisung;

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            sem_ausdruck_analysieren(speicher, semantik, anweisung->ausdruck.ausdruck, NULL);
        } break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            SEM_zone_t* block_zone = spf_sem_zone(speicher, bis_text("block"), semantik->zone);
            sem_zone_betreten(speicher, semantik, block_zone);
            {
                g32 anzahl_anweisungen = bis_feld_anzahl(anweisung->block.anweisungen);
                for (g32 i = 0; i < anzahl_anweisungen; ++i)
                {
                    Syn_Anweisung* syn_anweisung = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                    erg = sem_anweisung_analysieren(speicher, semantik, syn_anweisung, ziel_typ) || erg;
                }
            }
            sem_zone_verlassen(semantik);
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

            Syn_Ausdruck* bed = anweisung->solange.bedingung;
            sem_ausdruck_analysieren(speicher, semantik, bed, semantik->typen.bool_typ);
            if (Ausdruck_Gültig(bed) && Datentyp_Gültig(bed->datentyp) &&
                bed->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, bed->spanne, semantik->typen.bool_typ, bed->datentyp);
            }

            SEM_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
            sem_zone_betreten(speicher, semantik, solange_zone);
            {
                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                sem_anweisung_analysieren(speicher, semantik, anweisung->solange.rumpf, ziel_typ);
                bis_stapel_raus(&semantik->markierungen);
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            BIS_text_t weiter_markierung = sem_markierung_neu(speicher, semantik, bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(speicher, semantik, bis_text("raus"));

            // Bedingung in der aeusseren Zone analysieren, um Elementtyp fuer die Laufvariable zu bestimmen
            sem_ausdruck_analysieren(speicher, semantik, anweisung->für.bedingung, NULL);
            SEM_datentyp_t* lauf_dt = semantik->typen.g32;
            if (anweisung->für.bedingung != NULL && Datentyp_Gültig(anweisung->für.bedingung->datentyp))
            {
                if (anweisung->für.bedingung->datentyp->art == SPF_DATENTYP_ART_FELD &&
                    anweisung->für.bedingung->datentyp->feld.basis != NULL)
                {
                    lauf_dt = anweisung->für.bedingung->datentyp->feld.basis;
                }
                else
                {
                    lauf_dt = sem_typ_konkretisieren(semantik, anweisung->für.bedingung->datentyp);
                }
            }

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
                        BIS_text_t index_name = anweisung->für.index->ausdruck->bezeichner.wert;
                        SEM_symbol_t index_sym = sem_symbol_datentyp(
                            speicher, anweisung->für.index->spanne, SYM_VARIABLE, SYM_BEHANDELT, index_name, lauf_dt);
                        SEM_symbol_t* reg = sem_registrieren_symbol(
                            speicher, semantik, semantik->zone, index_name, &index_sym);
                        if (!reg)
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                                speicher, semantik->diagnostik, knoten->spanne, index_name);
                        }
                        anweisung->für.index->symbol = reg;
                        anweisung->für.index->datentyp = lauf_dt;
                    }
                }
                else
                {
                    BIS_text_t index_name = bis_text("es");
                    SEM_symbol_t index_sym = sem_symbol_datentyp(
                        speicher, knoten->spanne, SYM_VARIABLE, SYM_BEHANDELT, index_name, lauf_dt);
                    sem_registrieren_symbol(speicher, semantik, semantik->zone, index_name, &index_sym);
                }

                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                sem_anweisung_analysieren(speicher, semantik, anweisung->für.rumpf, ziel_typ);
                bis_stapel_raus(&semantik->markierungen);
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        {
            if (semantik->markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }
            (void)bis_stapel_schauen(&semantik->markierungen);
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
        {
            if (semantik->markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }
            (void)bis_stapel_schauen(&semantik->markierungen);
        } break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            if (ziel_typ == NULL)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }

            Syn_Ausdruck* ausdruck = anweisung->res.ausdruck;
            if (Ausdruck_Gültig(ausdruck))
            {
                sem_ausdruck_analysieren(speicher, semantik, ausdruck, ziel_typ);
                if (Datentyp_Gültig(ausdruck->datentyp) &&
                    !sem_datentypen_kompatibel(ziel_typ, ausdruck->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, ausdruck->spanne, ziel_typ, ausdruck->datentyp);
                }
            }
            else if (Datentyp_Gültig(ziel_typ) && ziel_typ->art != SPF_DATENTYP_ART_EINHEIT)
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, knoten->spanne, ziel_typ, semantik->typen.einheit);
            }

            erg = true;
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            Syn_Ausdruck* bedingung = anweisung->wenn.bedingung;
            sem_ausdruck_analysieren(speicher, semantik, bedingung, semantik->typen.bool_typ);

            if (Ausdruck_Gültig(bedingung) && Datentyp_Gültig(bedingung->datentyp) &&
                bedingung->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, bedingung->spanne, semantik->typen.bool_typ, bedingung->datentyp);
            }

            w32 dann_erg = false;
            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("wenn"), semantik->zone));
            {
                dann_erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.rumpf, ziel_typ);
            }
            sem_zone_verlassen(semantik);

            if (Anweisung_Gültig(anweisung->wenn.alternative))
            {
                w32 sonst_erg = false;
                sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("sonst"), semantik->zone));
                {
                    sonst_erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.alternative, ziel_typ);
                }
                sem_zone_verlassen(semantik);
                erg = dann_erg && sonst_erg;
            }
            else
            {
                // Ohne sonst-Zweig ist nicht garantiert, dass der Pfad zurueckgibt
                // Ausnahme: synthetisches `sonst` hat `wahr` als Bedingung
                w32 ist_unbedingt_wahr = (bedingung != NULL &&
                                          bedingung->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                                          bedingung->symbol == semantik->typen.symbol_wahr);
                erg = ist_unbedingt_wahr ? dann_erg : false;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            Syn_Ausdruck* ausdruck = anweisung->weiche.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, ausdruck, NULL);

            g32 anzahl_muster = bis_feld_anzahl(anweisung->weiche.muster);
            w32 alle_geben_zurück = anzahl_muster > 0;

            for (g32 i = 0; i < anzahl_muster; ++i)
            {
                SYN_muster_t* syn_muster = bis_feld_zgr_element(anweisung->weiche.muster, i);

                sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("muster"), semantik->zone));
                {
                    SEM_datentyp_t* muster_dt = (Ausdruck_Gültig(ausdruck) && Datentyp_Gültig(ausdruck->datentyp))
                        ? ausdruck->datentyp
                        : NULL;

                    sem_muster_analysieren(speicher, semantik, syn_muster->muster, muster_dt);
                    w32 arm_erg = sem_anweisung_analysieren(speicher, semantik, syn_muster->anweisung, ziel_typ);
                    alle_geben_zurück = alle_geben_zurück && arm_erg;
                }
                sem_zone_verlassen(semantik);
            }

            erg = alle_geben_zurück;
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

                if (!sem_ist_lwert(links))
                {
                    spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                        speicher, semantik->diagnostik, links->spanne, links);
                }
            }
            else if (links->datentyp == NULL)
            {
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                    speicher, semantik->diagnostik, links->spanne, links);
            }

            sem_ausdruck_analysieren(speicher, semantik, rechts, erwartet);
            if (Datentyp_Gültig(rechts->datentyp))
            {
                sem_datentyp_abschließen(speicher, semantik, rechts->datentyp->symbol, rechts->datentyp, false);
            }
            else if (rechts->datentyp == NULL)
            {
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                    speicher, semantik->diagnostik, rechts->spanne, rechts);
            }

            if (Datentyp_Gültig(links->datentyp) && Datentyp_Gültig(rechts->datentyp))
            {
                if (anweisung->zuweisung.op != NULL &&
                    anweisung->zuweisung.op->art != SPF_GLIED_ZUWEISUNG &&
                    !sem_datentyp_ist_arithmetisch(links->datentyp))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                        speicher, semantik->diagnostik, links->spanne);
                }

                if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, rechts->spanne, links->datentyp, rechts->datentyp);
                }
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            sem_anweisung_analysieren(speicher, semantik, anweisung->final.anweisung, NULL);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            sem_ausdruck_analysieren(speicher, semantik, anweisung->ausgabe.ausdruck, NULL);
        } break;

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        case AST_KNOTEN_ANWEISUNG_IMPORT:
        case AST_KNOTEN_ANWEISUNG_LADE:
        {
            // Keine weitere Typpruefung erforderlich
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_anweisung(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }

    return erg;
}
/* }}} */

void
sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname)
{
    SPF_modul_t* modul = spf_modul_importieren(schöpfer, semantik, dateiname, spf_spanne());
    sem_import_symbole_übernehmen(schöpfer->pspeicher, semantik, modul);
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

    return spf_sem_zone_symbol_registrieren(speicher, zone, name, symbol);
}

void
sem_zone_betreten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone)
{
    if (zone == NULL)
    {
        zone = spf_sem_zone(speicher, bis_text(""), semantik->zone);
    }

    semantik->zone = zone;
}

void
sem_zone_verlassen(SEM_t* semantik)
{
    if (semantik != NULL && semantik->zone != NULL && semantik->zone->über != NULL)
    {
        semantik->zone = semantik->zone->über;
    }
}

void
sem_system_zone_init(BIS_speicher_t* speicher, SEM_zone_t* zone)
{
    if (speicher == NULL || zone == NULL)
    {
        return;
    }

    SEM_datentyp_t* dt_bool = NULL;
    SEM_datentyp_t* dt_einheit = NULL;

#define I(N, A, M, G)                                                                                       \
    do {                                                                                                    \
        SEM_datentyp_t* _dt = sem_datentyp(speicher, (A), (G), true, (M));                                  \
        SEM_symbol_t _sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_DATENTYP, SYM_BEHANDELT, bis_text(#N), _dt); \
        SEM_symbol_t* _reg = spf_sem_zone_symbol_registrieren(speicher, zone, bis_text(#N), &_sym);         \
        if (_dt != NULL) { _dt->symbol = _reg; }                                                            \
        if ((A) == SPF_DATENTYP_ART_BOOL) { dt_bool = _dt; }                                                \
        if ((A) == SPF_DATENTYP_ART_EINHEIT) { dt_einheit = _dt; }                                          \
    } while (0)

    g32 m_nat = SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_VORZEICHENLOS;
    g32 m_ganz = SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH;

    I(n8,   SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,  1);
    I(n16,  SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,  2);
    I(n32,  SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,  4);
    I(n64,  SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,  8);
    I(n128, SPF_DATENTYP_ART_GANZE_ZAHL,   m_nat,  16);

    I(g8,   SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz, 1);
    I(g16,  SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz, 2);
    I(g32,  SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz, 4);
    I(g64,  SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz, 8);
    I(g128, SPF_DATENTYP_ART_GANZE_ZAHL,   m_ganz, 16);

    I(d32,  SPF_DATENTYP_ART_DEZIMAL_ZAHL, m_ganz, 4);
    I(d64,  SPF_DATENTYP_ART_DEZIMAL_ZAHL, m_ganz, 8);

    I(text,    SPF_DATENTYP_ART_TEXT,    SPF_DATENTYP_MERKMAL_INTRINSISCH, 16);
    I(bool,    SPF_DATENTYP_ART_BOOL,    SPF_DATENTYP_MERKMAL_INTRINSISCH, 4);
    I(einheit, SPF_DATENTYP_ART_EINHEIT, SPF_DATENTYP_MERKMAL_INTRINSISCH, 0);
#undef I

    if (dt_bool == NULL)
    {
        dt_bool = sem_system_typ_suchen(zone, "bool");
    }
    if (dt_einheit == NULL)
    {
        dt_einheit = sem_system_typ_suchen(zone, "einheit");
    }

    {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_WAHR);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, dt_bool);
        spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_UNWAHR);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, dt_bool);
        spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_NICHTS);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, dt_einheit);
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
