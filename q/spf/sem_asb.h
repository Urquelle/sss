#ifndef __SPF_sem_H__
#define __SPF_sem_H__

#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/operand.h"
#include "spf/zone.h"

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
    SPF_sem_ausdruck_t* ausdruck;
    SPF_sem_anweisung_t* rumpf;
};

struct SPF_sem_knoten_t
{
    g64 id;
    g32 art;
    SPF_spanne_t spanne;
    SPF_syn_knoten_t* syn_knoten;
};

struct SPF_sem_eigenschaft_t
{
    SPF_sem_operand_t* operand;
};

struct SPF_sem_ausdruck_t
{
    SPF_sem_knoten_t* basis;
    SPF_sem_operand_t* operand;

    union
    {
        struct
        {
            g32 op;
            SPF_sem_ausdruck_t* links;
            SPF_sem_ausdruck_t* rechts;
        } binär;

        struct
        {
            g32 op;
            SPF_sem_ausdruck_t* ausdruck;
        } unär;

        struct
        {
            SPF_sem_ausdruck_t* basis;
            SPF_sem_ausdruck_t* index;
        } index;

        struct
        {
            SPF_sem_ausdruck_t* basis;
            SPF_sem_symbol_t* eigenschaft;
        } eigenschaft;

        struct
        {
            SPF_sem_ausdruck_t* basis;
            BIS_Feld(SPF_knoten_ausdruck_t*) argumente;
        } aufruf;

        struct
        {
            SPF_sem_ausdruck_t* ausdruck;
        } ausführen;

        struct
        {
            SPF_sem_ausdruck_t* min;
            SPF_sem_ausdruck_t* max;
        } reihe;

        struct
        {
            BIS_Feld(SPF_sem_eigenschaft_t*) eigenschaften;
        } kompositum;
    };
};

struct SPF_sem_deklaration_t
{
    SPF_sem_knoten_t* basis;
    BIS_Feld(SPF_sem_symbol_t*) symbole;
    SPF_sem_datentyp_t* datentyp;
    SPF_sem_ausdruck_t* initialisierung;
    SPF_syn_deklaration_t* deklaration;

    union
    {
        struct
        {
            SPF_sem_anweisung_t* rumpf;
        } routine;
    };
};

struct SPF_sem_anweisung_t
{
    SPF_sem_knoten_t* basis;

    union
    {
        struct
        {
            SPF_sem_deklaration_t* deklaration;
        } deklaration;

        struct
        {
            SPF_sem_ausdruck_t* ausdruck;
        } ausdruck;

        struct
        {
            BIS_Feld(SPF_sem_knoten_t*) anweisungen;
        } block;

        struct
        {
            SPF_sem_symbol_t* index;
            SPF_sem_ausdruck_t* bedingung;
            SPF_sem_anweisung_t* rumpf;
            BIS_text_t weiter_markierung;
            BIS_text_t raus_markierung;
        } für;

        struct
        {
            SPF_sem_ausdruck_t* ausdruck;
        } res;

        struct
        {
            SPF_sem_ausdruck_t* bedingung;
            SPF_sem_anweisung_t* rumpf;
            SPF_sem_anweisung_t* alternative;
        } wenn;

        struct
        {
            SPF_sem_ausdruck_t* bedingung;
            SPF_sem_anweisung_t* rumpf;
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
            SPF_sem_ausdruck_t* ausdruck;
            BIS_Feld(SPF_sem_muster_t*) muster;
        } weiche;

        struct
        {
            SPF_glied_t* op;
            SPF_sem_ausdruck_t* links;
            SPF_sem_ausdruck_t* rechts;
        } zuweisung;

        struct
        {
            SPF_sem_anweisung_t* anweisung;
        } final;
    };
};

SPF_sem_muster_t* spf_sem_muster(BIS_speicher_t* speicher, SPF_syn_muster_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck, SPF_sem_anweisung_t* rumpf);
SPF_sem_knoten_t* spf_sem_knoten(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art);
SPF_sem_eigenschaft_t* spf_sem_eigenschaft(BIS_speicher_t* speicher, SPF_sem_operand_t* operand);

SPF_sem_ausdruck_t* spf_sem_ausdruck(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art, SPF_sem_operand_t* operand);
SPF_sem_ausdruck_t* spf_sem_ausdruck_binär(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, g32 op, SPF_sem_ausdruck_t* links, SPF_sem_ausdruck_t* rechts);
SPF_sem_ausdruck_t* spf_sem_ausdruck_bezeichner(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand);
SPF_sem_ausdruck_t* spf_sem_ausdruck_kompositum(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, BIS_Feld(SPF_sem_eigenschaft_t*) eigenschaften);
SPF_sem_ausdruck_t* spf_sem_ausdruck_index(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, SPF_sem_ausdruck_t* basis, SPF_sem_ausdruck_t* index);
SPF_sem_ausdruck_t* spf_sem_ausdruck_unär(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, g32 op, SPF_sem_ausdruck_t* ausdruck);
SPF_sem_ausdruck_t* spf_sem_ausdruck_aufruf(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, SPF_sem_ausdruck_t* basis, BIS_Feld(SPF_sem_ausdruck_t*) argumente);
SPF_sem_ausdruck_t* spf_sem_ausdruck_eigenschaft(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_operand_t* operand, SPF_sem_ausdruck_t* basis, SPF_sem_symbol_t* eigenschaft);

SPF_sem_anweisung_t* spf_sem_anweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art);
SPF_sem_anweisung_t* spf_sem_anweisung_ausdruck(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck);
SPF_sem_anweisung_t* spf_sem_anweisung_deklaration(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_deklaration_t* deklaration);
SPF_sem_anweisung_t* spf_sem_anweisung_block(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_anweisung_t*) anweisungen);
SPF_sem_anweisung_t* spf_sem_anweisung_solange(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* bedingung, SPF_sem_anweisung_t* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung);
SPF_sem_anweisung_t* spf_sem_anweisung_für(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_symbol_t* index, SPF_sem_ausdruck_t* bedingung, SPF_sem_anweisung_t* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung);
SPF_sem_anweisung_t* spf_sem_anweisung_sprung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_text_t markierung);
SPF_sem_anweisung_t* spf_sem_anweisung_res(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck);
SPF_sem_anweisung_t* spf_sem_anweisung_wenn(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* bedingung, SPF_sem_anweisung_t* rumpf, SPF_sem_anweisung_t* alternative);
SPF_sem_anweisung_t* spf_sem_anweisung_weiche(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_ausdruck_t* ausdruck, BIS_Feld(SPF_bestimmtes_muster_t*) muster);
SPF_sem_anweisung_t* spf_sem_anweisung_zuweisung(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_glied_t* op, SPF_sem_ausdruck_t* links, SPF_sem_ausdruck_t* rechts);
SPF_sem_anweisung_t* spf_sem_anweisung_final(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, SPF_sem_anweisung_t* anweisung);

SPF_sem_deklaration_t* spf_sem_deklaration(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, g32 art, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp, SPF_sem_ausdruck_t* initialisierung /* = nullptr */);
SPF_sem_deklaration_t* spf_sem_deklaration_routine(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp, SPF_sem_anweisung_t* rumpf);
SPF_sem_deklaration_t* spf_sem_deklaration_option(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp);
SPF_sem_deklaration_t* spf_sem_deklaration_schablone(BIS_speicher_t* speicher, SPF_syn_knoten_t* syn_knoten, BIS_Feld(SPF_sem_symbol_t*) symbole, SPF_sem_datentyp_t* datentyp);
SPF_sem_asb_t* spf_sem_asb(BIS_speicher_t* speicher, SPF_sem_zone_t* system, SPF_sem_zone_t* global);

#endif

