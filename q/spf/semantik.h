#ifndef __SPF_SEMANTIK_H__
#define __SPF_SEMANTIK_H__

#include "bis/stapel.h"
#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/datentyp.h"
#include "spf/schöpfer.h"
#include "spf/symbol.h"
#include "spf/zone.h"

typedef struct SEM_basis_typen_t   SEM_basis_typen_t;
typedef struct SEM_weiche_kontext_t SEM_weiche_kontext_t;
typedef struct SEM_t               SEM_t;

struct SEM_weiche_kontext_t
{
    SEM_datentyp_t* erwarteter_typ;
    SEM_datentyp_t* ermittelter_typ;
    w32 hat_wert;
    w32 ist_ausdruck;
    SEM_weiche_kontext_t* über;
};

struct SEM_basis_typen_t
{
    SEM_datentyp_t* n8;
    SEM_datentyp_t* n16;
    SEM_datentyp_t* n32;
    SEM_datentyp_t* n64;
    SEM_datentyp_t* n128;

    SEM_datentyp_t* g8;
    SEM_datentyp_t* g16;
    SEM_datentyp_t* g32;
    SEM_datentyp_t* g64;
    SEM_datentyp_t* g128;

    SEM_datentyp_t* dez32;
    SEM_datentyp_t* dez64;

    SEM_datentyp_t* text;
    SEM_datentyp_t* bool_typ;
    SEM_datentyp_t* einheit;
    SEM_datentyp_t* ungültig;
    SEM_datentyp_t* literal_ganzzahl;
    SEM_datentyp_t* literal_dezimalzahl;

    SEM_symbol_t* symbol_wahr;
    SEM_symbol_t* symbol_unwahr;
    SEM_symbol_t* symbol_nichts;
};

struct SEM_t
{
    SEM_zone_t* zone;
    SEM_zone_t* system;
    SEM_zone_t* global;
    SEM_basis_typen_t typen;
    SPF_diagnostik_t* diagnostik;
    SYN_asb_t* asb;
    Syn_Deklaration* hauptmethode;
    g32 markierung_index;
    BIS_stapel_t markierungen;
    SEM_weiche_kontext_t* weiche_kontext;
    SEM_datentyp_t* aktuelle_routine_rückgabe;
    SEM_datentyp_t* aktuelle_routine_typ;
};

SEM_t* sem_neu(BIS_speicher_t* speicher, SYN_asb_t* syn_asb, SEM_zone_t* system, SEM_zone_t* global);
void sem_init(BIS_speicher_t* speicher, SEM_t* semantik, SYN_asb_t* asb, SEM_zone_t* system, SEM_zone_t* global);
BIS_text_t sem_markierung_neu(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t markierung);
void sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode);
void sem_system_zone_init(BIS_speicher_t* speicher, SEM_zone_t* zone);

SEM_symbol_t* sem_registrieren_symbol(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, BIS_text_t name, SEM_symbol_t* symbol);

void sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik);
void sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, w32 mit_hauptmethode);
void sem_datentypen_abschließen(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_datentyp_abschließen(BIS_speicher_t* speicher, struct SEM_t* semantik, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp, w32 basis_eines_zeigers);
void sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_variable_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_routine_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_variante_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_schablone_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration, w32 zirkularität_ignorieren);

w32 sem_anweisung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* über);
void sem_deklaration_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t name, SYN_knoten_t* knoten);
SEM_datentyp_t* sem_spezifizierung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* spezifizierung);
void sem_ausdruck_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ausdruck, SEM_datentyp_t* erwarteter_datentyp);
SEM_symbol_t* sem_bezeichner_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t bezeichner);
void sem_muster_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_muster_knoten_t* muster, SEM_datentyp_t* datentyp);

void sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname);

void sem_zone_betreten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone);
void sem_zone_verlassen(SEM_t* semantik);

#endif
