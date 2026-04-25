#ifndef __SPF_SEMANTIK_H__
#define __SPF_SEMANTIK_H__

#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/operand.h"
#include "spf/symbol.h"
#include "spf/zone.h"
#include "spf/sem_asb.h"
#include "spf/schöpfer.h"

typedef struct SEM_t SEM_t;

struct SEM_t
{
    SEM_zone_t* zone;
    SEM_zone_t* system;
    SEM_zone_t* global;
    SPF_diagnostik_t* diagnostik;
    SYN_asb_t* syn_asb;
    SEM_asb_t* sem_asb;

    SEM_symbol_t* hauptmethode;
    BIS_Feld(SYN_knoten_t*) schablonen;
};

SEM_t* sem_neu(BIS_speicher_t* speicher, SYN_asb_t* syn_asb, SEM_zone_t* system, SEM_zone_t* global);
void sem_init(BIS_speicher_t* speicher, SEM_t* semantik, SYN_asb_t* asb, SEM_zone_t* system /* = NULL */, SEM_zone_t* global /* = NULL */);
BIS_text_t sem_markierung_neu(BIS_text_t markierung);
SEM_asb_t* sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode);
void sem_system_zone_init(BIS_speicher_t* speicher, SEM_zone_t *zone);

SEM_symbol_t* sem_registrieren_symbol(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, BIS_text_t name, SEM_symbol_t* symbol);
w32 sem_ist_registriert(SEM_t* semantik, BIS_text_t name);

void sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik);
void sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, w32 mit_hauptmethode);
void sem_datentypen_abschließen(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_datentyp_abschließen(BIS_speicher_t* speicher, struct SEM_t* semantik, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp, w32 basis_eines_zeigers);
void sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik);
Sem_Deklaration* sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
Sem_Deklaration* sem_variable_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
Sem_Deklaration* sem_routine_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
Sem_Deklaration* sem_option_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
Sem_Deklaration* sem_schablone_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration, w32 zirkularität_ignorieren /* = false */);

w32 sem_anweisung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* anweisung, SEM_datentyp_t* über /* = NULL */, Sem_Anweisung** bestimmte_anweisung /* = NULL */);
Sem_Deklaration* sem_deklaration_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* deklaration);
SEM_datentyp_t* sem_spezifizierung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* spezifizierung);
Sem_Ausdruck* spf_sem_ausdruck_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ausdruck, SEM_datentyp_t* erwarteter_datentyp /* = NULL */);
SEM_symbol_t* sem_bezeichner_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t bezeichner);
Sem_Ausdruck* sem_muster_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* muster, SEM_datentyp_t* datentyp);

void sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname);
w32 sem_operanden_kompatibel(SPF_sem_operand_t* ziel, SPF_sem_operand_t* quelle);

void sem_zone_betreten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t *zone /* = NULL */);
void sem_zone_verlassen(SEM_t* semantik);

#endif

