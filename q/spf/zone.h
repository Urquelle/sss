#ifndef __SPF_ZONE_H__
#define __SPF_ZONE_H__

#include "bis/definitionen.h"
#include "bis/text.h"
#include "bis/feld.h"
#include "bis/tabelle.h"

struct SEM_symbol_t;

typedef struct SEM_zone_t SEM_zone_t;
// Ein Vertrag, den der Typ hinter dem Namen erfüllen muss: `T | V` einer Ausprägung, `Ego` in einer Vorgabe
typedef struct SEM_schranke_t
{
    BIS_text_t name;
    struct SEM_datentyp_t* typ;
    struct SEM_datentyp_t* vertrag;
} SEM_schranke_t;

struct SEM_zone_t
{
    BIS_Feld(SEM_symbol_t) symbole;
    BIS_tabelle_t* index; // O(1) Nachschlagetabelle: name -> SEM_symbol_t*
    BIS_text_t name;
    // Dateiebene eines Moduls: `|Pfad{alle Werte seiner #parameter}`, bei jedem Lauf gleich; im Programm selbst leer
    BIS_text_t modulkennung;
    SEM_zone_t* über;
    w32 ist_routine; // Parameter und Rumpf einer Routine
    BIS_Feld(SEM_schranke_t) schranken; // der Typparameter in dieser Zone (semantik_schranke.c)
    w32 ist_lambda;  // ebenso, eines Lambdas: lokale Variablen darüber sind sichtbar, aber nicht benutzbar
    w32 nur_mitglieder; // Felder oder Fälle eines Typs: nur über ihn erreichbar, nie über die Kette
};

SEM_zone_t* spf_sem_zone(BIS_speicher_t* speicher, BIS_text_t name, SEM_zone_t* über);
// Die `modulkennung` des Moduls, in dem `zone` liegt
BIS_text_t spf_sem_zone_modulkennung(const SEM_zone_t* zone);
struct SEM_symbol_t* spf_sem_zone_symbol_registrieren(BIS_speicher_t* speicher, SEM_zone_t* zone, BIS_text_t name, struct SEM_symbol_t* symbol);
// Lässt den Namen von `symbol` dieses finden. Das bisher gefundene bleibt in `symbole` und muss in der Kette von
// `symbol` stehen
void spf_sem_zone_symbol_voranstellen(BIS_speicher_t* speicher, SEM_zone_t* zone, struct SEM_symbol_t* symbol);
w32 spf_sem_zone_symbol_ist_registriert(SEM_zone_t* zone, BIS_text_t name);
struct SEM_symbol_t* spf_sem_zone_symbol_suchen(SEM_zone_t* zone, BIS_text_t name, w32 über_suche);
struct SEM_symbol_t* spf_sem_zone_symbol(SEM_zone_t* zone, g32 index);

#endif
