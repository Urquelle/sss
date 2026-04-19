#ifndef __SPF_SEMANTIK_H__
#define __SPF_SEMANTIK_H__

#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/operand.h"
#include "spf/symbol.h"
#include "spf/zone.h"
#include "spf/sem_asb.h"
#include "spf/schöpfer.h"

typedef struct SPF_semantik_t SPF_semantik_t;

struct SPF_semantik_t
{
    SPF_sem_zone_t* zone;
    SPF_sem_zone_t* system;
    SPF_sem_zone_t* global;
    SPF_diagnostik_t* diagnostik;
    SPF_syn_asb_t* syn_asb;
    SPF_sem_asb_t* sem_asb;

    SPF_sem_symbol_t* hauptmethode;
    BIS_Feld(SPF_syn_knoten_t*) schablonen;
};

SPF_semantik_t* spf_semantik(BIS_speicher_t* speicher, SPF_syn_asb_t* syn_asb, SPF_sem_zone_t* system, SPF_sem_zone_t* global);
void spf_semantik_init(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_syn_asb_t* asb, SPF_sem_zone_t* system /* = NULL */, SPF_sem_zone_t* global /* = NULL */);
BIS_text_t spf_sem_markierung_erstellen(BIS_text_t markierung);
SPF_sem_asb_t* spf_sem_starten(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik, w32 mit_hauptmethode);
void spf_sem_system_zone_initialisieren(BIS_speicher_t* speicher, SPF_sem_zone_t *zone);

SPF_sem_symbol_t* spf_sem_registrieren_symbol(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_zone_t* zone, BIS_text_t name, SPF_sem_symbol_t* symbol);
w32 spf_sem_ist_registriert(SPF_semantik_t* semantik, BIS_text_t name);

void spf_sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik);
void spf_sem_deklarationen_registrieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik);
void spf_sem_symbole_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, w32 mit_hauptmethode);
void spf_sem_datentypen_abschließen(BIS_speicher_t* speicher, SPF_semantik_t* semantik);
void spf_sem_datentyp_abschließen(BIS_speicher_t* speicher, struct SPF_semantik_t* semantik, SPF_sem_symbol_t* symbol, SPF_sem_datentyp_t* datentyp, w32 basis_eines_zeigers);
void spf_sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SPF_semantik_t* semantik);
void spf_sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik);
Spf_SemDeklaration* spf_sem_symbol_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_symbol_t* symbol, SPF_syn_knoten_t* deklaration);
Spf_SemDeklaration* spf_sem_variable_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_symbol_t* symbol, SPF_syn_knoten_t* deklaration);
Spf_SemDeklaration* spf_sem_routine_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_symbol_t* symbol, SPF_syn_knoten_t* deklaration);
Spf_SemDeklaration* spf_sem_option_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_symbol_t* symbol, SPF_syn_knoten_t* deklaration);
Spf_SemDeklaration* spf_sem_schablone_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_symbol_t* symbol, SPF_syn_knoten_t* deklaration, w32 zirkularität_ignorieren /* = false */);

w32 spf_sem_anweisung_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_syn_knoten_t* anweisung, SPF_sem_datentyp_t* über /* = NULL */, Spf_SemAnweisung** bestimmte_anweisung /* = NULL */);
Spf_SemDeklaration* spf_sem_deklaration_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_syn_knoten_t* deklaration);
SPF_sem_datentyp_t* spf_sem_spezifizierung_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_syn_knoten_t* spezifizierung);
Spf_SemAusdruck* spf_sem_ausdruck_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_syn_knoten_t* ausdruck, SPF_sem_datentyp_t* erwarteter_datentyp /* = NULL */);
SPF_sem_symbol_t* spf_sem_bezeichner_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, BIS_text_t bezeichner);
Spf_SemAusdruck* spf_sem_muster_analysieren(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_syn_knoten_t* muster, SPF_sem_datentyp_t* datentyp);

void spf_sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SPF_semantik_t* semantik, BIS_text_t dateiname);
w32 spf_sem_operanden_kompatibel(SPF_sem_operand_t* ziel, SPF_sem_operand_t* quelle);

void spf_sem_zone_betreten(BIS_speicher_t* speicher, SPF_semantik_t* semantik, SPF_sem_zone_t *zone /* = NULL */);
void spf_sem_zone_verlassen(SPF_semantik_t* semantik);

#endif

