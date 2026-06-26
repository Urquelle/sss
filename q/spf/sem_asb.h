#ifndef __SPF_sem_H__
#define __SPF_sem_H__

#include "spf/asb.h"
#include "spf/datentyp.h"
#include "spf/operand.h"
#include "spf/zone.h"

#define Sem_Ausdruck    SEM_knoten_t
#define Sem_Deklaration SEM_knoten_t
#define Sem_Anweisung   SEM_knoten_t

typedef struct SEM_knoten_t      SEM_knoten_t;
typedef struct SEM_muster_t      SEM_muster_t;
typedef struct SEM_eigenschaft_t SEM_eigenschaft_t;
typedef struct SEM_ausdruck_t    SEM_ausdruck_t;
typedef struct SEM_anweisung_t   SEM_anweisung_t;
typedef struct SEM_deklaration_t SEM_deklaration_t;
typedef struct SEM_asb_t         SEM_asb_t;

struct SEM_asb_t
{
    SEM_zone_t* system;
    SEM_zone_t* global;
    BIS_Feld(SEM_knoten_t*) anweisungen;
};

struct SEM_muster_t
{
    Sem_Ausdruck*  ausdruck;
    Sem_Anweisung* rumpf;
};

struct SEM_eigenschaft_t
{
    SPF_sem_operand_t* operand;
};

struct SEM_ausdruck_t
{
    SPF_sem_operand_t* operand;

    union {
        struct
        {
            g32           op;
            Sem_Ausdruck* links;
            Sem_Ausdruck* rechts;
        } binär;

        struct
        {
            g32           op;
            Sem_Ausdruck* ausdruck;
        } unär;

        struct
        {
            Sem_Ausdruck* basis;
            Sem_Ausdruck* index;
        } index;

        struct
        {
            Sem_Ausdruck* basis;
            SEM_symbol_t* eigenschaft;
        } eigenschaft;

        struct
        {
            Sem_Ausdruck* basis;
            BIS_Feld(SPF_knoten_ausdruck_t*) argumente;
        } aufruf;

        struct
        {
            Sem_Ausdruck* ausdruck;
        } ausführen;

        struct
        {
            Sem_Ausdruck* min;
            Sem_Ausdruck* max;
        } reihe;

        struct
        {
            BIS_Feld(SEM_eigenschaft_t*) eigenschaften;
        } kompositum;
    };
};

struct SEM_deklaration_t
{
    SEM_symbol_t*      symbol;
    SEM_datentyp_t*    datentyp;
    Sem_Ausdruck*      initialisierung;
    SYN_deklaration_t* deklaration;

    union {
        struct
        {
            BIS_Feld(Sem_Anweisung*) rumpf;
            BIS_Feld(Sem_Deklaration*) parameter;
            SEM_datentyp_t* rückgabe;
        } routine;
    };
};

struct SEM_anweisung_t
{
    union {
        struct
        {
            Sem_Deklaration* deklaration;
        } deklaration;

        struct
        {
            Sem_Ausdruck* ausdruck;
        } ausdruck;

        struct
        {
            BIS_Feld(SEM_knoten_t*) anweisungen;
        } block;

        struct
        {
            SEM_symbol_t*  index;
            Sem_Ausdruck*  bedingung;
            Sem_Anweisung* rumpf;
            BIS_text_t     weiter_markierung;
            BIS_text_t     raus_markierung;
        } für;

        struct
        {
            Sem_Ausdruck* ausdruck;
        } res;

        struct
        {
            Sem_Ausdruck*  bedingung;
            Sem_Anweisung* rumpf;
            Sem_Anweisung* alternative;
        } wenn;

        struct
        {
            Sem_Ausdruck*  bedingung;
            Sem_Anweisung* rumpf;
            BIS_text_t     weiter_markierung;
            BIS_text_t     raus_markierung;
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
            Sem_Ausdruck* ausdruck;
            BIS_Feld(SEM_muster_t*) muster;
        } weiche;

        struct
        {
            SPF_glied_t*  op;
            Sem_Ausdruck* links;
            Sem_Ausdruck* rechts;
        } zuweisung;

        struct
        {
            Sem_Anweisung* anweisung;
        } final;
    };
};

struct SEM_knoten_t
{
    g64           id;
    g32           art;
    SPF_spanne_t  spanne;
    SYN_knoten_t* syn_knoten;

    union {
        SEM_ausdruck_t*    ausdruck;
        SEM_deklaration_t* deklaration;
        SEM_anweisung_t*   anweisung;
    };
};

SEM_muster_t*      sem_muster(BIS_speicher_t* speicher, SYN_muster_t* syn_knoten, Sem_Ausdruck* ausdruck, Sem_Anweisung* rumpf);
SEM_eigenschaft_t* sem_eigenschaft(BIS_speicher_t* speicher, SPF_sem_operand_t* operand);
SEM_knoten_t*      sem_knoten(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, g32 art);

w32                sem_ausdruck_gültig(Sem_Ausdruck* ausdruck);
Sem_Ausdruck*      sem_ausdruck(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, g32 art, SPF_sem_operand_t* operand);
Sem_Ausdruck*      sem_ausdruck_ungültig(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten);
Sem_Ausdruck*      sem_ausdruck_binär(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, g32 op, Sem_Ausdruck* links, Sem_Ausdruck* rechts);
Sem_Ausdruck*      sem_ausdruck_bezeichner(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand);
Sem_Ausdruck*      sem_ausdruck_kompositum(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, BIS_Feld(SEM_eigenschaft_t*) eigenschaften);
Sem_Ausdruck*      sem_ausdruck_index(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Sem_Ausdruck* basis, Sem_Ausdruck* index);
Sem_Ausdruck*      sem_ausdruck_unär(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, g32 op, Sem_Ausdruck* ausdruck);
Sem_Ausdruck*      sem_ausdruck_aufruf(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Sem_Ausdruck* basis, BIS_Feld(Sem_Ausdruck*) argumente);
Sem_Ausdruck*      sem_ausdruck_eigenschaft(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Sem_Ausdruck* basis, SEM_symbol_t* eigenschaft);
Sem_Ausdruck*      sem_ausdruck_reihe(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_sem_operand_t* operand, Sem_Ausdruck* min, Sem_Ausdruck* max);

Sem_Anweisung*     sem_anweisung(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, g32 art);
Sem_Anweisung*     sem_anweisung_ausdruck(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Ausdruck* ausdruck);
Sem_Anweisung*     sem_anweisung_deklaration(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Deklaration* deklaration);
Sem_Anweisung*     sem_anweisung_block(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, BIS_Feld(Sem_Anweisung*) anweisungen);
Sem_Anweisung*     sem_anweisung_solange(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Ausdruck* bedingung, Sem_Anweisung* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung);
Sem_Anweisung*     sem_anweisung_für(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SEM_symbol_t* index, Sem_Ausdruck* bedingung, Sem_Anweisung* rumpf, BIS_text_t weiter_markierung, BIS_text_t raus_markierung);
Sem_Anweisung*     sem_anweisung_sprung(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, BIS_text_t markierung);
Sem_Anweisung*     sem_anweisung_res(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Ausdruck* ausdruck);
Sem_Anweisung*     sem_anweisung_wenn(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Ausdruck* bedingung, Sem_Anweisung* rumpf, Sem_Anweisung* alternative);
Sem_Anweisung*     sem_anweisung_weiche(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Ausdruck* ausdruck, BIS_Feld(SPF_bestimmtes_muster_t*) muster);
Sem_Anweisung*     sem_anweisung_zuweisung(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SPF_glied_t* op, Sem_Ausdruck* links, Sem_Ausdruck* rechts);
Sem_Anweisung*     sem_anweisung_final(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, Sem_Anweisung* anweisung);

Sem_Deklaration*   sem_deklaration(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, g32 art, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp, Sem_Ausdruck* initialisierung /* = nullptr */);
Sem_Deklaration*   sem_deklaration_ungültig(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten);
Sem_Deklaration*   sem_deklaration_routine(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp, BIS_Feld(Sem_Anweisung*) rumpf, BIS_Feld(SEM_deklaration_t*) parameter, SEM_datentyp_t* rückgabe);
Sem_Deklaration*   sem_deklaration_option(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp);
Sem_Deklaration*   sem_deklaration_schablone(BIS_speicher_t* speicher, SYN_knoten_t* syn_knoten, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp);
SEM_asb_t*         sem_asb(BIS_speicher_t* speicher, SEM_zone_t* system, SEM_zone_t* global);

#endif
