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

#include <assert.h>

g32 global_semantik_markierung_index = 0;
// INFO: pair<weiter_markierung, raus_markierung>
BIS_stapel_t global_markierungen;

#define SSS_HAUPTMETHODE "Ausführen"

SPF_semantik_t*
spf_semantik(BIS_speicher_t* speicher, SPF_syn_asb_t* asb, SPF_sem_zone_t* system /* = NULL */, SPF_sem_zone_t* global /* = NULL */)
{
    SPF_semantik_t* erg = speicher->Anfordern(speicher, sizeof(SPF_semantik_t));

    spf_semantik_init(erg, asb, system, global);

    return erg;
}

void
spf_semantik_init(SPF_semantik_t* semantik, SPF_syn_asb_t* asb, SPF_sem_zone_t* system /* = NULL */, SPF_sem_zone_t* global /* = NULL */)
{
    semantik->syn_asb = asb;
    semantik->system = system;
    semantik->global = global;
    semantik->zone = semantik->global;
    semantik->hauptmethode = NULL;
}

SPF_sem_asb_t*
spf_sem_starten(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik, w32 mit_hauptmethode)
{
    semantik->sem_asb = spf_sem_asb(schöpfer->pspeicher, semantik->system, semantik->global);

    spf_sem_importe_registrieren(schöpfer, semantik);
    spf_sem_deklarationen_registrieren(schöpfer->pspeicher, semantik);
    spf_sem_symbole_analysieren(schöpfer->pspeicher, semantik, mit_hauptmethode);

    if (mit_hauptmethode)
    {
        if (semantik->hauptmethode == NULL)
        {
            SPF_syn_knoten_t* knoten = bis_feld_zgr_element(semantik->syn_asb->anweisungen, 0);
            SPF_fehler_t* fehler = spf_fehler(schöpfer->pspeicher, bis_text("Die Hauptmethode \"" SSS_HAUPTMETHODE "\" muss im Programm vorhanden sein."));
            spf_diagnostik_melden_fehler(schöpfer->pspeicher, semantik->diagnostik, knoten->spanne, fehler);

            return NULL;
        }

        spf_sem_globale_anweisungen_der_hauptmethode_zuordnen(schöpfer->pspeicher, semantik);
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
                spf_diagnostik_melden_fehler_bezeichner(schöpfer->pspeicher, semantik->diagnostik, deklaration->spanne, name);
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
        SPF_syn_knoten_t* anweisung = bis_feld_zgr_element(semantik->syn_asb->anweisungen, anweisung_idx);
        if (anweisung->art != SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SPF_syn_knoten_t* deklaration = anweisung->anweisung->deklaration.deklaration;
        g32 anzahl_namen = bis_feld_anzahl(deklaration->deklaration->namen);
        for (g32 namen_idx = 0; namen_idx < anzahl_namen; ++namen_idx)
        {
            BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->deklaration->namen, namen_idx);
            switch (deklaration->art)
            {
                case SPF_SYN_KNOTEN_DEKLARATION_IMPORT:
                {
                    // INFO: deklaration "import" wird bereits in der methode importe_registrieren behandelt.
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_VARIABLE:
                {
                    SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(speicher, deklaration->spanne, SPF_SYM_VARIABLE, SPF_SYM_UNBEHANDELT, name, NULL);
                    deklaration->deklaration->symbol = symbol;

                    if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, deklaration->spanne, name);
                    }
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_ROUTINE:
                {
                    BIS_Feld(SPF_sem_datentyp_t) parameter = bis_feld_zgr(speicher, sizeof(SPF_sem_datentyp_t));
                    SPF_sem_datentyp_t* datentyp = spf_sem_datentyp_routine(speicher, parameter, NULL, deklaration);
                    SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(
                        speicher,
                        deklaration->spanne,
                        SPF_SYM_ROUTINE, SPF_SYM_UNBEHANDELT,
                        name,
                        datentyp);

                    datentyp->symbol = symbol;
                    datentyp->deklaration = deklaration;
                    deklaration->deklaration->symbol = symbol;

                    if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, deklaration->spanne, name);
                    }
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_SCHABLONE:
                {
                    SPF_sem_datentyp_t* datentyp = spf_sem_datentyp_schablone(speicher, deklaration);
                    SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(
                        speicher,
                        deklaration->spanne,
                        SPF_SYM_DATENTYP, SPF_SYM_BEHANDELT,
                        name,
                        datentyp);

                    datentyp->symbol = symbol;
                    datentyp->deklaration = deklaration;
                    deklaration->deklaration->symbol = symbol;

                    bis_feld_zgr_hinzufügen(speicher, &semantik->schablonen, deklaration);

                    if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, deklaration->spanne, name);
                    }
                } break;

                case SPF_SYN_KNOTEN_DEKLARATION_OPTION:
                {
                    SPF_sem_datentyp_t* datentyp = spf_sem_datentyp_option(speicher, NULL, deklaration);
                    SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(
                        speicher,
                        deklaration->spanne,
                        SPF_SYM_DATENTYP, SPF_SYM_UNBEHANDELT,
                        name, datentyp);

                    datentyp->symbol = symbol;
                    datentyp->deklaration = deklaration;
                    deklaration->deklaration->symbol = symbol;

                    if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, name, symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, deklaration->spanne, name);
                    }
                } break;

                default:
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(speicher, semantik->diagnostik, deklaration->spanne, deklaration);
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
            if (bis_text_ist_gleich(symbol->name, bis_text(SSS_HAUPTMETHODE)) == 0 &&
                symbol->art == SPF_SYM_ROUTINE)
            {
                semantik->hauptmethode = symbol;
            }
        }

        SPF_sem_deklaration_t* sem_deklaration = spf_sem_symbol_analysieren(speicher, semantik, symbol, deklaration);
        if (sem_deklaration != NULL)
        {
            SPF_sem_anweisung_t* sem_anweisung = spf_sem_anweisung_deklaration(speicher, anweisung, sem_deklaration);
            bis_feld_zgr_hinzufügen(speicher, &semantik->sem_asb->anweisungen, sem_anweisung);
        }
    }
}

SPF_sem_deklaration_t*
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
        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, deklaration->spanne, spf_fehler(speicher, bis_text("Zirkuläre Abhängigkeit")));
        return NULL;
    }

    symbol->status = SPF_SYM_IN_BEHANDLUNG;

    SPF_sem_deklaration_t* erg = NULL;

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
    symbol->status = SPF_SYM_BEHANDELT;

    return erg;
}

void
spf_sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t*speicher, SPF_semantik_t* semantik)
{
    assert(semantik->hauptmethode);
    SPF_sem_deklaration_t* dekl = semantik->hauptmethode->deklaration;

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

        SPF_sem_anweisung_t* sem_anweisung = NULL;
        spf_sem_anweisung_analysieren(speicher, semantik, anweisung, NULL, &sem_anweisung);
        assert(sem_anweisung);

        bis_feld_zgr_hinzufügen(speicher, &globale_anweisungen, sem_anweisung);
    }

    SPF_sem_anweisung_t* globaler_block = spf_sem_anweisung_block(speicher, NULL, globale_anweisungen);
    // BIS_Feld(SPF_sem_anweisung_t*) block_anweisungen = bis_feld(sizeof(SPF_sem_anweisung_t*));
    // bis_feld_hinzufügen(&block_anweisungen, globaler_block);
    // SPF_sem_anweisung_t* neuer_rumpf = spf_sem_anweisung_block(speicher, NULL, block_anweisungen);

    dekl->routine.rumpf = globaler_block;
}

SPF_sem_deklaration_t*
spf_sem_variable_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration)
{
    SPF_sem_datentyp_t* datentyp = NULL;
    SPF_sem_deklaration_t* erg = NULL;
    SPF_sem_ausdruck_t* initialisierung = NULL;

    if (deklaration->deklaration->spezifizierung != NULL)
    {
        datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, deklaration->deklaration->spezifizierung);
        spf_sem_datentyp_abschließen(speicher, semantik, datentyp, false);
    }

    if (deklaration->deklaration->initialisierung != NULL)
    {
        initialisierung = spf_sem_ausdruck_analysieren(speicher, semantik, deklaration->deklaration->initialisierung, datentyp);

        if (datentyp == NULL)
        {
            datentyp = initialisierung->operand->datentyp;
        }
        else
        {
            if (!spf_sem_datentypen_kompatibel(datentyp, initialisierung->operand->datentyp, false))
            {
                SPF_spanne_t spanne = deklaration->deklaration->initialisierung->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, datentyp, initialisierung->operand->datentyp);
            }
        }
    }

    if (datentyp == NULL)
    {
        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentyp konnte nicht ermittelt oder abgeleitet werden."));
        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, deklaration->spanne, fehler);

        return NULL;
    }

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    erg = spf_sem_deklaration(speicher, deklaration, deklaration->art, symbole, datentyp, initialisierung);

    return erg;
}

SPF_sem_deklaration_t*
spf_sem_routine_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration)
{
    SPF_sem_datentyp_t* datentyp = symbol->datentyp;
    SPF_syn_knoten_t* routine = deklaration->deklaration->routine.ausdruck;
    BIS_feld_t parameter_liste = routine->ausdruck->routine.parameter;

    g32 anzahl_elemente = bis_feld_anzahl(parameter_liste);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SPF_syn_knoten_t* parameter = bis_feld_zgr_element(parameter_liste, i);
        SPF_sem_datentyp_t* parameter_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, parameter->deklaration->spezifizierung);
        spf_sem_datentyp_abschließen(speicher, semantik, parameter_datentyp, false);

        if (parameter_datentyp == NULL)
        {
            assert(!"meldung erstatten");
            return NULL;
        }

        SPF_syn_knoten_t* initialisierung = parameter->deklaration->initialisierung;
        if (initialisierung)
        {
            SPF_sem_ausdruck_t* parameter_op = spf_sem_ausdruck_analysieren(speicher, semantik, initialisierung, parameter_datentyp);
        }

        SPF_sem_symbol_t* parameter_symbol = spf_sem_symbol_datentyp(
            speicher,
            parameter->spanne,
            SPF_SYM_VARIABLE,
            SPF_SYM_BEHANDELT,
            *(BIS_text_t*)bis_feld_zgr_element(parameter->deklaration->namen, 0),
            parameter_datentyp);

        if (!spf_sem_registrieren_symbol(speicher, semantik, symbol->zone, parameter_symbol->name, parameter_symbol))
        {
            spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, parameter->spanne, parameter_symbol->name);
            return NULL;
        }

        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.parameter, parameter_datentyp);
    }

    SPF_sem_datentyp_t* rückgabe = Datentyp_Nihil;
    if (routine->ausdruck->routine.rückgabe)
    {
        rückgabe = spf_sem_spezifizierung_analysieren(speicher, semantik, routine->ausdruck->routine.rückgabe);
    }

    datentyp->routine.rückgabe = rückgabe;

    // INFO: eine funktionsdeklaration kann ohne rumpf auskommen.
    SPF_sem_anweisung_t* rumpf = NULL;
    if (routine->ausdruck->routine.rumpf != NULL)
    {
        SPF_sem_zone_t* z = symbol->zone;
        z->über = semantik->zone;

        spf_sem_zone_betreten(speicher, semantik, symbol->zone);
        {
            w32 erg = spf_sem_anweisung_analysieren(speicher, semantik, routine->ausdruck->routine.rumpf, datentyp->routine.rückgabe, &rumpf);
#if 0
            auto reduzierer = Reduzierer();
            rumpf = reduzierer.anweisung_transformieren(rumpf);
#endif

            if (!erg && rückgabe != Datentyp_Nihil)
            {
                SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("nicht alle codepfade geben einen wert zurück."));
                spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, routine->ausdruck->routine.rückgabe->spanne, fehler);
            }
        }
        spf_sem_zone_verlassen(semantik);
    }

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    SPF_sem_deklaration_t* erg = spf_sem_deklaration_routine(speicher, deklaration, symbole, datentyp, rumpf);

    return erg;
}

SPF_sem_deklaration_t*
spf_sem_option_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_sem_symbol_t* symbol,
    SPF_syn_knoten_t* deklaration)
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
            SPF_syn_deklaration_t* eigenschaft = bis_feld_zgr_element(option->ausdruck->option.eigenschaften, i);
            SPF_sem_datentyp_t* dt = NULL;
            if (eigenschaft->spezifizierung)
            {
                dt = spf_sem_spezifizierung_analysieren(speicher, semantik, eigenschaft->spezifizierung);
            }

            SPF_sem_operand_t* op = NULL;
            if (eigenschaft->initialisierung)
            {
                SPF_sem_ausdruck_t* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, eigenschaft->initialisierung, dt);
                op = ausdruck->operand;
            }

            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->namen);
            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(eigenschaft->namen, name_idx);
                spf_sem_datentyp_option_eigenschaft_hinzufügen(speicher, datentyp, dt, op, name);
                // datentyp->eigenschaft_hinzufügen(dt, op, name);
            }
        }
    }
    spf_sem_zone_verlassen(semantik);

    spf_sem_datentyp_abschließen(speicher, semantik, datentyp, false);

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    SPF_sem_deklaration_t* erg = spf_sem_deklaration_option(speicher, deklaration, symbole, datentyp);

    return erg;
}

SPF_sem_deklaration_t*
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
        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentyp mit zirkulärer abhängigkeit."));
        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, deklaration->spanne, fehler);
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
            SPF_sem_deklaration_t* dt = spf_sem_deklaration_analysieren(speicher, semantik, eigenschaft);

            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);
            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                größe += dt->datentyp->größe;

                if (!spf_sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, dt->datentyp, versatz, name))
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("eigenschaft bereits bekannt."));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, deklaration->spanne, fehler);
                    return NULL;
                }
                versatz += dt->datentyp->größe;
            }
        }
    }
    spf_sem_zone_verlassen(semantik);

    datentyp->größe = größe;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;

    BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
    bis_feld_zgr_hinzufügen(speicher, &symbole, symbol);
    SPF_sem_deklaration_t* erg = spf_sem_deklaration_schablone(speicher, deklaration, symbole, datentyp);

    return erg;
}

SPF_sem_ausdruck_t*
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
            SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(speicher, muster->spanne, SPF_SYM_VARIABLE, SPF_SYM_BEHANDELT, name, datentyp);
            if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol))
            {
                spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, muster->spanne, name);
            }

            SPF_sem_operand_t* operand = spf_sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0);
            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_bezeichner(speicher, muster, operand);

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            if (datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("kompositum ausdruck kann nur bei einer schablone angewendet werden"));
                spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, muster->spanne, fehler);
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
                        SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(
                            speicher,
                            kompositum_eigenschaft->spanne,
                            SPF_SYM_VARIABLE,
                            SPF_SYM_BEHANDELT,
                            kompositum_eigenschaft->name,
                            schablone_eigenschaft->datentyp);

                        if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol))
                        {
                            spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, kompositum_eigenschaft->spanne, kompositum_eigenschaft->name);
                        }

                        SPF_sem_ausdruck_t* kompositum_eigenschaft_ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, kompositum_eigenschaft->ausdruck, NULL);

                        if (spf_sem_datentypen_kompatibel(
                            schablone_eigenschaft->datentyp,
                            kompositum_eigenschaft_ausdruck->operand->datentyp, false) == SPF_DATENTYP_KOMPATIBILITÄT_INKOMPATIBEL)
                        {
                            SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentyp des ausdrucks ist nicht kompatibel mit dem datentyp der eigenschaft"));
                            SPF_meldung_t* meldung = spf_meldung(speicher, kompositum_eigenschaft->spanne, fehler);
                            spf_diagnostik_melden(speicher, semantik->diagnostik, meldung);

                            // "datentyp des ausdrucks {} ist nicht kompatibel mit dem datentyp der eigenschaft {}",
                            //     kompositum_eigenschaft_ausdruck->operand()->datentyp()->symbol()->name(),
                            //     schablone_eigenschaft->datentyp()->symbol()->name()));
                        }

                        eigenschaft_gefunden = true;

                        kompositum_eigenschaft_ausdruck->operand->symbol = symbol;

                        bis_feld_zgr_hinzufügen(speicher, &eigenschaften, spf_sem_eigenschaft(speicher, kompositum_eigenschaft_ausdruck->operand));

                        break;
                    }
                }

                if (!eigenschaft_gefunden)
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("eigenschaft in der schablone nicht vorhanden"));
                    spf_diagnostik_melden_fehler(
                        speicher,
                        semantik->diagnostik,
                        kompositum_eigenschaft->spanne,
                        fehler);
                }
            }

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_kompositum(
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

SPF_sem_deklaration_t*
spf_sem_deklaration_analysieren(BIS_speicher_t* speicher,
    SPF_semantik_t* semantik,
    SPF_syn_knoten_t* knoten)
{
    SPF_syn_deklaration_t* deklaration = knoten->deklaration;
    switch (knoten->art)
    {
        case SPF_SYN_KNOTEN_DEKLARATION_VARIABLE:
        {
            SPF_syn_knoten_t* spezifizierung  = deklaration->spezifizierung;
            SPF_syn_knoten_t* syn_init = deklaration->initialisierung;

            SPF_sem_datentyp_t* dt_spez = NULL;
            if (spezifizierung)
            {
                dt_spez = spf_sem_spezifizierung_analysieren(speicher, semantik, spezifizierung);
                spf_sem_datentyp_abschließen(speicher, semantik, dt_spez, false);
            }

            SPF_sem_datentyp_t* dt_init = dt_spez;
            SPF_sem_ausdruck_t* sem_init = NULL;
            if (syn_init)
            {
                sem_init = spf_sem_ausdruck_analysieren(speicher, semantik, syn_init, dt_spez);
                dt_init = sem_init->operand->datentyp;
                spf_sem_datentyp_abschließen(speicher, semantik, dt_init, false);
            }

            if (dt_spez == NULL && dt_init != NULL)
            {
                dt_spez = dt_init;
            }

            if (!spf_sem_datentypen_kompatibel(dt_spez, dt_init, false))
            {
                SPF_spanne_t spanne = deklaration->initialisierung->spanne;
                SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentyp der spezifizierung und der initialisierung sind nicht kompatibel."));
                spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, spanne, fehler);
            }

            SPF_sem_datentyp_t* datentyp = dt_spez
                    ? dt_spez
                    : dt_init;

            BIS_Feld(SPF_sem_symbol_t) symbole = bis_feld_zgr(speicher, sizeof(SPF_sem_symbol_t));
            g32 anzahl_namen = bis_feld_anzahl(deklaration->namen);
            for (g32 i = 0; i < anzahl_namen; ++i)
            {
                BIS_text_t name = *(BIS_text_t*) bis_feld_zgr_element(deklaration->namen, i);
                SPF_sem_symbol_t* sym = spf_sem_symbol_datentyp(
                    speicher,
                    knoten->spanne,
                    SPF_SYM_VARIABLE,
                    SPF_SYM_BEHANDELT,
                    name,
                    datentyp);

                if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, sym->name, sym))
                {
                    spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, knoten->spanne, name);
                }

                bis_feld_zgr_hinzufügen(speicher, &symbole, sym);
            }

            SPF_sem_deklaration_t* erg = spf_sem_deklaration(speicher, knoten, knoten->art, symbole, datentyp, NULL);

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
                SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("Kein bekannter Datentyp."));
                spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne, fehler);
                return NULL;
            }

            return symbol->datentyp;
        } break;

        case SPF_SYN_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            SPF_syn_spezifizierung_t* feld = spezifizierung;

            SPF_sem_datentyp_t* basis_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, feld->feld.basis);
            SPF_sem_ausdruck_t* index = NULL;
            SPF_sem_datentyp_t* index_datentyp = NULL;

            if (feld->feld.index)
            {
                index = spf_sem_ausdruck_analysieren(speicher, semantik, feld->feld.index, NULL);

                if (index != NULL && index->operand != NULL && index->operand->datentyp != NULL)
                {
                    index_datentyp = index->operand->datentyp;
                }
            }

            SPF_sem_datentyp_t* erg = spf_sem_datentyp_feld(speicher, basis_datentyp, index_datentyp);

            return erg;
        } break;

        case SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            SPF_sem_datentyp_t* basis_datentyp = spf_sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->zeiger.basis);

            SPF_sem_datentyp_t* erg = spf_sem_datentyp_zeiger(speicher, basis_datentyp);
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
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentyp konnte nicht ermittelt werden."));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne, fehler);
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
spf_sem_datentyp_abschließen(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_datentyp_t* datentyp, w32 basis_eines_zeigers)
{
    if (datentyp->ist_abgeschlossen)
    {
        return;
    }

    switch (datentyp->art)
    {
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            spf_sem_schablone_analysieren(speicher, semantik, datentyp->symbol, datentyp->deklaration, basis_eines_zeigers);
        } break;

        case SPF_DATENTYP_ART_FELD:
        {
            /*assert(!"Feld Datentyp abschließen");*/
        } break;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            spf_sem_datentyp_abschließen(speicher, semantik, datentyp->zeiger.basis, true);
        } break;

        /*default: assert(!"implementieren"); break;*/
    }
}

SPF_sem_ausdruck_t*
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

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(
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

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(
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

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(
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

            if (symbol == NULL)
            {
                SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("{} konnte in der aktuellen zone nicht augelöst werden."));
                spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne, fehler);
                return NULL;
            }

            g32 merkmale = 0;
            if (symbol->datentyp && spf_sem_datentyp_ist_arithmetisch(symbol->datentyp))
            {
                merkmale = SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck(
                speicher,
                knoten,
                knoten->art,
                spf_sem_operand_mit_symbol(speicher, symbol, merkmale)
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_INDEX:
        {
            SPF_sem_ausdruck_t* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.basis, NULL);
            if (basis == NULL)
            {
                return NULL;
            }

            SPF_sem_ausdruck_t* index = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->index.index, NULL);
            if (index == NULL)
            {
                return NULL;
            }

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_index(
                speicher,
                knoten,
                index->operand,
                basis,
                index
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_UNÄR:
        {
            SPF_sem_ausdruck_t* sem_ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->unär.ausdruck, NULL);

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_unär(
                speicher,
                knoten,
                sem_ausdruck->operand,
                ausdruck->unär.op,
                sem_ausdruck
            );

            return erg;
        } break;

        case SPF_SYN_KNOTEN_AUSDRUCK_BINÄR:
        {
            SPF_sem_ausdruck_t* links  = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->binär.links, NULL);
            SPF_sem_ausdruck_t* rechts = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->binär.rechts, NULL);

            if (ausdruck->binär.op >= SPF_SYN_AUSDRUCK_BINÄR_ADDITION && ausdruck->binär.op <= SPF_SYN_AUSDRUCK_BINÄR_MODULO
            ||  ausdruck->binär.op >= SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && ausdruck->binär.op <= SPF_SYN_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS)
            {
                if (!spf_sem_datentyp_ist_arithmetisch(links->operand->datentyp))
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("arithmetischen operanden erwartet"));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, ausdruck->binär.links->spanne, fehler);
                    return NULL;
                }

                if (!spf_sem_datentyp_ist_arithmetisch(rechts->operand->datentyp))
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("arithmetischen operanden erwartet"));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, ausdruck->binär.rechts->spanne, fehler);
                    return NULL;
                }

                if (!spf_sem_datentypen_kompatibel(links->operand->datentyp, rechts->operand->datentyp, false))
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentypen nicht kompatibel."));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne, fehler);
                    return NULL;
                }

                SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_binär(
                    speicher,
                    knoten,
                    spf_sem_operand_mit_datentyp(speicher, links->operand->datentyp, SPF_SEM_OPERAND_MERKMAL_0),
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
                    links->operand->datentyp,
                    rechts->operand->datentyp,
                    false))
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("datentypen nicht kompatibel."));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne, fehler);
                    return NULL;
                }

                SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_binär(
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
            SPF_sem_ausdruck_t* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->aufruf.basis, NULL);
            if (basis == NULL)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            if (basis->operand->symbol->art != SPF_SYM_ROUTINE)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            SPF_sem_datentyp_t* routine_dt = basis->operand->datentyp;
            g32 anzahl_parameter = bis_feld_anzahl(routine_dt->routine.parameter);
            g32 anzahl_argumente = bis_feld_anzahl(ausdruck->aufruf.argumente);

            if (anzahl_parameter != anzahl_argumente)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            BIS_Feld(SPF_sem_ausdruck_t) argumente = bis_feld_zgr(speicher, sizeof(SPF_sem_ausdruck_t));
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SPF_sem_datentyp_t* parameter = bis_feld_zgr_element(routine_dt->routine.parameter, i);
                SPF_syn_knoten_t* argument = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
                SPF_sem_ausdruck_t* sem_arg = spf_sem_ausdruck_analysieren(speicher, semantik, argument, parameter);

                if (!spf_sem_datentypen_kompatibel(
                    parameter,
                    sem_arg->operand->datentyp,
                    false))
                {
                    assert(!"meldung erstatten");
                    return NULL;
                }

                bis_feld_zgr_hinzufügen(speicher, &argumente, sem_arg);
            }

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_aufruf(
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
            SPF_sem_ausdruck_t* basis = spf_sem_ausdruck_analysieren(speicher, semantik, ausdruck->eigenschaft.basis, NULL);
            if (basis == NULL)
            {
                assert(!"meldung erstatten");
                return NULL;
            }

            if (basis->operand->symbol != NULL &&
                basis->operand->symbol->art == SPF_SYM_MODUL)
            {
                assert(ausdruck->eigenschaft.eigenschaft->art == SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER);
                SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(
                    basis->operand->symbol->zone,
                    ausdruck->eigenschaft.eigenschaft->ausdruck->bezeichner.wert,
                    true);

                SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_eigenschaft(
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
                if (basis->operand->datentyp == NULL)
                {
                    assert(!"meldung erstatten");
                    return NULL;
                }

                spf_sem_datentyp_abschließen(speicher, semantik, basis->operand->datentyp, false);

                assert(ausdruck->eigenschaft.eigenschaft->art == SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER);
                BIS_text_t name = ausdruck->eigenschaft.eigenschaft->ausdruck->bezeichner.wert;
                SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(
                    basis->operand->datentyp->symbol->zone,
                    name,
                    true);

                if (symbol == NULL)
                {
                    SPF_fehler_t* fehler = spf_fehler(
                        speicher,
                        bis_text("eigenschaft ist nicht teil der datenstruktur"));

                    spf_diagnostik_melden_fehler(
                        speicher,
                        semantik->diagnostik,
                        ausdruck->eigenschaft.eigenschaft->spanne,
                        fehler);
                }

                SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_eigenschaft(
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
            if (ausdruck->kompositum.spezifizierung == NULL && erwarteter_datentyp == NULL)
            {
                SPF_sem_symbol_t* symbol = spf_sem_symbol_datentyp(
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

                        SPF_sem_ausdruck_t* op = spf_sem_ausdruck_analysieren(speicher, semantik, eigenschaft->ausdruck, NULL);
                        spf_sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, datentyp, versatz, eigenschaft->name);
                        SPF_sem_symbol_t* eigenschaft_symbol = spf_sem_symbol_datentyp(
                            speicher,
                            eigenschaft->spanne,
                            SPF_SYM_VARIABLE,
                            SPF_SYM_BEHANDELT,
                            eigenschaft->name,
                            op->operand->datentyp);

                        if (!spf_sem_registrieren_symbol(speicher, semantik, z, symbol->name, symbol))
                        {
                            spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, eigenschaft->spanne, symbol->name);
                        }

                        versatz += op->operand->datentyp->größe;
                        größe += op->operand->datentyp->größe;
                    }
                }
                spf_sem_zone_verlassen(semantik);

                datentyp->größe = größe;
                spf_sem_datentyp_abschließen(speicher, semantik, datentyp, false);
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

                    spf_sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp, false);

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
                    spf_sem_datentyp_abschließen(speicher, semantik, deklarierter_datentyp, false);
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
                SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("benamte eigenschaften können nur mit schablonen verwendet werden"));
                spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne, fehler);
                return NULL;
            }

            BIS_Feld(SPF_sem_eigenschaft_t) eigenschaften = bis_feld_zgr(speicher, sizeof(SPF_sem_eigenschaft_t));
            g32 anzahl_eigenschaften = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
            for (g32 i = 0; i < anzahl_eigenschaften; ++i)
            {
                SPF_syn_ausdruck_kompositum_eigenschaft_t* eigenschaft = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
                if (ausdruck->kompositum.ist_benamt && !eigenschaft->ist_benamt)
                {
                    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("wenn eine eigenschaft benamt wird, müssen alle eigenschaften benamt werden."));
                    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne, fehler);
                    return NULL;
                }

                spf_sem_datentyp_abschließen(speicher, semantik, datentyp, false);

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
                        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("eigenschaft konnte in der schablone nicht gefunden werden."));
                        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne, fehler);
                        return NULL;
                    }

                    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(datentyp->symbol->zone, eigenschaft->name, false);
                    if (symbol == NULL)
                    {
                        SPF_fehler_t* fehler = spf_fehler(speicher, bis_text("eigenschaft konnte in der schablone nicht gefunden werden."));
                        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, eigenschaft->ausdruck->spanne, fehler);
                        return NULL;
                    }

                    SPF_sem_eigenschaft_t* sem_eigenschaft = spf_sem_eigenschaft(
                        speicher,
                        spf_sem_operand_mit_symbol(speicher, symbol, SPF_SEM_OPERAND_MERKMAL_0));
                    bis_feld_zgr_hinzufügen(speicher, &eigenschaften, sem_eigenschaft);
                }
            }

            SPF_sem_ausdruck_t* erg = spf_sem_ausdruck_kompositum(
                speicher,
                knoten,
                spf_sem_operand_mit_datentyp(speicher, datentyp, SPF_SEM_OPERAND_MERKMAL_0),
                eigenschaften
            );

            return erg;
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannter_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
            assert(!"unbekannter ausdruck");
        } break;
    }

    return NULL;
}

w32
spf_sem_anweisung_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik,
    SPF_syn_knoten_t* knoten,
    SPF_sem_datentyp_t* ziel_typ,
    SPF_sem_anweisung_t** erg_param)
{
    assert(erg_param);
    w32 erg = false;
    SPF_syn_anweisung_t* anweisung = knoten->anweisung;

    switch (knoten->art)
    {
        case SPF_SYN_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            SPF_sem_ausdruck_t* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->ausdruck.ausdruck, NULL);
            if (ausdruck != NULL)
            {
                *erg_param = spf_sem_anweisung_ausdruck(speicher, knoten, ausdruck);
            }
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_BLOCK:
        {
            BIS_Feld(SPF_sem_anweisung_t) block_anweisungen = bis_feld_zgr(speicher, sizeof(SPF_sem_anweisung_t));
            g32 anzahl_anweisungen = bis_feld_anzahl(anweisung->block.anweisungen);
            for (g32 i = 0; i < anzahl_anweisungen; ++i)
            {
                SPF_syn_knoten_t* syn_anweisung = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                SPF_sem_anweisung_t *sem_anweisung = NULL;
                erg = spf_sem_anweisung_analysieren(speicher, semantik, syn_anweisung, ziel_typ, &sem_anweisung) || erg;
                assert(sem_anweisung);
                bis_feld_zgr_hinzufügen(speicher, &block_anweisungen, sem_anweisung);
            }

            *erg_param = spf_sem_anweisung_block(speicher, knoten, block_anweisungen);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            SPF_sem_deklaration_t* sem_deklaration = spf_sem_deklaration_analysieren(speicher, semantik, anweisung->deklaration.deklaration);

            *erg_param = spf_sem_anweisung_deklaration(speicher, knoten, sem_deklaration);
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t weiter_markierung = spf_sem_markierung_erstellen(bis_text("weiter"));
            BIS_text_t raus_markierung = spf_sem_markierung_erstellen(bis_text("raus"));

            SPF_sem_ausdruck_t* bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->solange.bedingung, Datentyp_Bool);

            SPF_sem_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
            SPF_sem_anweisung_t* rumpf = NULL;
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
            SPF_sem_ausdruck_t* bedingung = NULL;
            SPF_sem_anweisung_t* für_rumpf = NULL;

            spf_sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("für"), semantik->zone));
            {
                if (anweisung->für.index != NULL)
                {
                    assert(anweisung->für.index->art == SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER);
                    BIS_text_t für_index_symbol_name = anweisung->für.index->ausdruck->bezeichner.wert;
                    für_index_symbol = spf_sem_symbol_datentyp(
                        speicher,
                        anweisung->für.index->spanne,
                        SPF_SYM_VARIABLE,
                        SPF_SYM_BEHANDELT,
                        für_index_symbol_name,
                        NULL
                    );

                    if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, für_index_symbol->name, für_index_symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, knoten->spanne, für_index_symbol_name);
                    }
                }
                else
                {
                    für_index_symbol = spf_sem_symbol_datentyp(
                        speicher,
                        spf_spanne(),
                        SPF_SYM_VARIABLE,
                        SPF_SYM_BEHANDELT,
                        bis_text("it"),
                        NULL
                    );

                    if (!spf_sem_registrieren_symbol(speicher, semantik, semantik->zone, für_index_symbol->name, für_index_symbol))
                    {
                        spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, knoten->spanne, bis_text("it"));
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
                spf_diagnostik_melden_fehler(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne,
                    spf_fehler(speicher, bis_text("Kein gültiger Bereich für diese Anweisung.")));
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
                spf_diagnostik_melden_fehler(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne,
                    spf_fehler(speicher, bis_text("Kein gültiger Bereich für diese Anweisung.")));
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
                spf_diagnostik_melden_fehler(
                    speicher,
                    semantik->diagnostik,
                    knoten->spanne,
                    spf_fehler(speicher, bis_text("nur eine funktion kann ein ergebnis zurückgeben.")));
                return false;
            }

            SPF_sem_ausdruck_t* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->res.ausdruck, ziel_typ);

            if (!spf_sem_datentypen_kompatibel(ziel_typ, ausdruck->operand->datentyp, false))
            {
                SPF_spanne_t spanne = ausdruck->basis->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, ziel_typ, ausdruck->operand->datentyp);
            }

            *erg_param = spf_sem_anweisung_res(
                speicher,
                knoten,
                ausdruck);

            erg = true;
        } break;

        case SPF_SYN_KNOTEN_ANWEISUNG_WENN:
        {
            SPF_sem_ausdruck_t* bedingung = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->wenn.bedingung, ziel_typ);
            if (bedingung->operand->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                assert(!"meldung erstatten");
            }

            SPF_sem_anweisung_t* rumpf = NULL;
            spf_sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text(""), semantik->zone));
            {
                erg = spf_sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.rumpf, ziel_typ, &rumpf);
            }
            spf_sem_zone_verlassen(semantik);

            SPF_sem_anweisung_t* sonst = NULL;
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
            SPF_sem_ausdruck_t* ausdruck = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->weiche.ausdruck, NULL);

            BIS_Feld(SPF_sem_muster_t) sem_muster = bis_feld_zgr(speicher, sizeof(SPF_sem_muster_t));
            g32 anzahl_muster = bis_feld_anzahl(anweisung->weiche.muster);
            for (g32 i = 0; i < anzahl_muster; ++i)
            {
                SPF_syn_muster_t* syn_muster = bis_feld_zgr_element(anweisung->weiche.muster, i);
                SPF_sem_ausdruck_t* sem_ausdruck = NULL;
                SPF_sem_anweisung_t* rumpf = NULL;

                spf_sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("muster"), semantik->zone));
                {
                    sem_ausdruck = spf_sem_muster_analysieren(speicher, semantik, syn_muster->muster, ausdruck->operand->datentyp);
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
            SPF_sem_ausdruck_t* links  = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->zuweisung.links, NULL);
            spf_sem_datentyp_abschließen(speicher, semantik, links->operand->datentyp, false);

            SPF_sem_ausdruck_t* rechts = spf_sem_ausdruck_analysieren(speicher, semantik, anweisung->zuweisung.rechts, links->operand->datentyp);
            spf_sem_datentyp_abschließen(speicher, semantik, rechts->operand->datentyp, false);

            if (!spf_sem_datentypen_kompatibel(links->operand->datentyp, rechts->operand->datentyp, false))
            {
                SPF_spanne_t spanne = rechts->basis->spanne;
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher,
                    semantik->diagnostik,
                    spanne,
                    links->operand->datentyp,
                    rechts->operand->datentyp);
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
            SPF_sem_anweisung_t* final_anweisung = NULL;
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
            spf_diagnostik_melden_fehler_bezeichner(speicher, semantik->diagnostik, symbol->spanne, symbol->name);
        }
    }
}

w32
spf_sem_registrieren_symbol(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_zone_t* zone, BIS_text_t name, SPF_sem_symbol_t* symbol)
{
    if (zone == NULL)
    {
        return false;
    }

    w32 erg = spf_sem_zone_symbol_registrieren(speicher, zone, name, symbol);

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
    Datentyp_##D = speicher->Anfordern(speicher, sizeof(SPF_sem_datentyp_t)); \
    *Datentyp_##D = (SPF_sem_datentyp_t){ .art = A, .merkmale = M, .größe = G, .ist_abgeschlossen = true }; \
    SPF_sem_symbol_t* sym_##N = spf_sem_symbol_datentyp(speicher, spf_spanne(), SPF_SYM_DATENTYP, SPF_SYM_BEHANDELT, bis_text(#N), Datentyp_##D); \
    Datentyp_##D->symbol = sym_##N; \
    spf_sem_zone_symbol_registrieren(speicher, zone, bis_text(#N), sym_##N)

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
    I(bool,  Bool,  SPF_DATENTYP_ART_GANZE_ZAHL, SPF_DATENTYP_MERKMAL_0, 4);
    I(nihil, Nihil, SPF_DATENTYP_ART_NIHIL, SPF_DATENTYP_MERKMAL_0, 4);
#undef I
}

BIS_text_t
spf_sem_markierung_erstellen(BIS_text_t markierung)
{
    char erg[1024];
    sprintf(erg, "%s_%d", markierung.daten, global_semantik_markierung_index++);

    return bis_text(erg);
}
