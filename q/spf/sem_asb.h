#ifndef __SPF_sem_H__
#define __SPF_sem_H__

#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/operand.h"
#include "spf/zone.h"

#define Spf_SemAusdruck SPF_sem_knoten_t
#define Spf_SemDeklaration SPF_sem_knoten_t
#define Spf_SemAnweisung SPF_sem_knoten_t

typedef struct SPF_sem_knoten_t            SPF_sem_knoten_t;
typedef struct SPF_sem_muster_t            SPF_sem_muster_t;
typedef struct SPF_sem_eigenschaft_t       SPF_sem_eigenschaft_t;
typedef struct SPF_sem_ausdruck_t          SPF_sem_ausdruck_t;
typedef struct SPF_sem_anweisung_t         SPF_sem_anweisung_t;
typedef struct SPF_sem_deklaration_t       SPF_sem_deklaration_t;
typedef struct SPF_sem_asb_t               SPF_sem_asb_t;

struct SPF_sem_asb_t
{
    SPF_sem_zone_t* system;
    SPF_sem_zone_t* global;
    BIS_Feld(SPF_sem_knoten_t*) anweisungen;
};

struct SPF_sem_muster_t
{
    Spf_SemAusdruck* ausdruck;
    Spf_SemAnweisung* rumpf;
};

struct SPF_sem_eigenschaft_t
{
    SPF_sem_operand_t* operand;
};

struct SPF_sem_ausdruck_t
{
    SPF_sem_operand_t* operand;

    union
    {
        struct
        {
            g32 op;
            Spf_SemAusdruck* links;
            Spf_SemAusdruck* rechts;
        } binär;

        struct
        {
            g32 op;
            Spf_SemAusdruck* ausdruck;
        } unär;

        struct
        {
            Spf_SemAusdruck* basis;
            Spf_SemAusdruck* index;
        } index;

        struct
        {
            Spf_SemAusdruck* basis;
            SPF_sem_symbol_t* eigenschaft;
        } eigenschaft;

        struct
        {
            Spf_SemAusdruck* basis;
            BIS_Feld(SPF_knoten_ausdruck_t*) argumente;
        } aufruf;

        struct
        {
            Spf_SemAusdruck* ausdruck;
        } ausführen;

        struct
        {
            Spf_SemAusdruck* min;
            Spf_SemAusdruck* max;
        } reihe;

        struct
        {
            BIS_Feld(SPF_sem_eigenschaft_t*) eigenschaften;
        } kompositum;
    };
};

struct SPF_sem_deklaration_t
{
    BIS_Feld(SPF_sem_symbol_t*) symbole;
    SPF_sem_datentyp_t* datentyp;
    Spf_SemAusdruck* initialisierung;
    SPF_syn_deklaration_t* deklaration;

    union
    {
        struct
        {
            Spf_SemAnweisung* rumpf;
        } routine;
    };
};

struct SPF_sem_anweisung_t
{
    union
    {
        struct
        {
            Spf_SemDeklaration* deklaration;
        } deklaration;

        struct
        {
            Spf_SemAusdruck* ausdruck;
        } ausdruck;

        struct
        {
            BIS_Feld(SPF_sem_knoten_t*) anweisungen;
        } block;

        struct
        {
            SPF_sem_symbol_t* index;
            Spf_SemAusdruck* bedingung;
            Spf_SemAnweisung* rumpf;
            BIS_text_t weiter_markierung;
            BIS_text_t raus_markierung;
        } für;

        struct
        {
            Spf_SemAusdruck* ausdruck;
        } res;

        struct
        {
            Spf_SemAusdruck* bedingung;
            Spf_SemAnweisung* rumpf;
            Spf_SemAnweisung* alternative;
        } wenn;

        struct
        {
            Spf_SemAusdruck* bedingung;
            Spf_SemAnweisung* rumpf;
            BIS_text_t weiter_markierung;
            BIS_text_t raus_markierung;
        } solange;

        struct
        {
            BIS_text_t markierung;
        } sprung;

        struct
        {
            BIS_text_t markierung;
        } markierung;

        struct
        {
            Spf_SemAusdruck* ausdruck;
            BIS_Feld(SPF_sem_muster_t*) muster;
        } weiche;

        struct
        {
            SPF_glied_t* op;
            Spf_SemAusdruck* links;
            Spf_SemAusdruck* rechts;
        } zuweisung;

        struct
        {
            Spf_SemAnweisung* anweisung;
        } final;
    };
};

struct SPF_sem_knoten_t
{
    g64 id;
    g32 art;
    SPF_spanne_t spanne;
    SPF_syn_knoten_t* syn_knoten;

    union
    {
        SPF_sem_ausdruck_t* ausdruck;
        SPF_sem_deklaration_t* deklaration;
        SPF_sem_anweisung_t* anweisung;
    };
};

SPF_sem_muster_t* spf_sem_muster(BIS_speicher_t* speicher, SPF_syn_muster_t* syn_knoten, Spf_SemAusdruck* ausdruck, Spf_SemAnweisung* rumpf);
SPF_sem_eigenschaft_t* spf_sem_eigenschaft(BIS_speicher_t* speicher, SPF_sem_operand_t* operand);
SPF_sem_knoten_t* spf_sem_knoten(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art);

w32 sem_ausdruck_gültig(Spf_SemAusdruck* ausdruck);
Spf_SemAusdruck* spf_sem_ausdruck(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art, SPF_sem_operand_t* operand);
Spf_SemAusdruck* spf_sem_knoten_ausdruck_ungültig(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten);
Spf_SemAusdruck* spf_sem_ausdruck_binär(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, g32 op, Spf_SemAusdruck* links, Spf_SemAusdruck* rechts);
Spf_SemAusdruck* spf_sem_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand);
Spf_SemAusdruck* spf_sem_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, BIS_Feld(SPF_sem_eigenschaft_t*) eigenschaften);
Spf_SemAusdruck* spf_sem_ausdruck_index(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Spf_SemAusdruck* basis, Spf_SemAusdruck* index);
Spf_SemAusdruck* spf_sem_ausdruck_unär(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, g32 op, Spf_SemAusdruck* ausdruck);
Spf_SemAusdruck* spf_sem_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Spf_SemAusdruck* basis, BIS_Feld(Spf_SemAusdruck*) argumente);
Spf_SemAusdruck* spf_sem_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Spf_SemAusdruck* basis, SPF_sem_symbol_t* eigenschaft);
Spf_SemAusdruck* spf_sem_ausdruck_reihe(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Spf_SemAusdruck* min, Spf_SemAusdruck* max);

Spf_SemAnweisung* spf_sem_anweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art);
Spf_SemAnweisung* spf_sem_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAusdruck* ausdruck);
Spf_SemAnweisung* spf_sem_anweisung_deklaration(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemDeklaration* deklaration);
Spf_SemAnweisung* spf_sem_anweisung_block(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(Spf_SemAnweisung*) anweisungen);
Spf_SemAnweisung* spf_sem_anweisung_solange(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAusdruck* bedingung, Spf_SemAnweisung* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung);
Spf_SemAnweisung* spf_sem_anweisung_für(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_symbol_t* index, Spf_SemAusdruck* bedingung, Spf_SemAnweisung* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung);
Spf_SemAnweisung* spf_sem_anweisung_sprung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_text_t markierung);
Spf_SemAnweisung* spf_sem_anweisung_res(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAusdruck* ausdruck);
Spf_SemAnweisung* spf_sem_anweisung_wenn(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAusdruck* bedingung, Spf_SemAnweisung* rumpf, Spf_SemAnweisung* alternative);
Spf_SemAnweisung* spf_sem_anweisung_weiche(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAusdruck* ausdruck, BIS_Feld(SPF_bestimmtes_muster_t*) muster);
Spf_SemAnweisung* spf_sem_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_glied_t* op, Spf_SemAusdruck* links, Spf_SemAusdruck* rechts);
Spf_SemAnweisung* spf_sem_anweisung_final(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, Spf_SemAnweisung* anweisung);

Spf_SemDeklaration* spf_sem_deklaration(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp, Spf_SemAusdruck* initialisierung /* = nullptr */);
Spf_SemDeklaration* spf_sem_deklaration_ungültig(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten);
Spf_SemDeklaration* spf_sem_deklaration_routine(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp, Spf_SemAnweisung* rumpf);
Spf_SemDeklaration* spf_sem_deklaration_option(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp);
Spf_SemDeklaration* spf_sem_deklaration_schablone(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp);
SPF_sem_asb_t* spf_sem_asb(BIS_speicher_t* speicher, SPF_sem_zone_t* system, SPF_sem_zone_t* global);

#endif

