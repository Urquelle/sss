#ifndef __SPF_TRANSFORMATOR_H__
#define __SPF_TRANSFORMATOR_H__

#include "bis/feld.h"
#include "bis/text.h"
#include "spf/datentyp.h"
#include "spf/sem_asb.h"
#include "spf/symbol.h"

typedef struct IR_transformator_t IR_transformator_t;
typedef struct IR_knoten_t IR_knoten_t;
typedef struct IR_anweisung_t IR_anweisung_t;
typedef struct IR_routine_t IR_routine_t;
typedef struct IR_operator_t IR_operator_t;
typedef struct IR_lvalue_t IR_lvalue_t;

enum {
  IR_KNOTEN_ART_UNBEKANNT = 0,
  IR_KNOTEN_ART_ANWEISUNG = 1,
  IR_KNOTEN_ART_ROUTINE = 2,
};

enum {
  SPF_IR_ANWEISUNG_ART_UNBEKANNT = 0,
  SPF_IR_ANWEISUNG_ART_KONSTANTE,
  SPF_IR_ANWEISUNG_ART_IDENTITÄT,
  SPF_IR_ANWEISUNG_ART_LOAD,
  SPF_IR_ANWEISUNG_ART_STORE,
  SPF_IR_ANWEISUNG_ART_LOAD_EIGENSCHAFT,
  SPF_IR_ANWEISUNG_ART_STORE_EIGENSCHAFT,
  SPF_IR_ANWEISUNG_ART_VERZWEIGUNG,
  SPF_IR_ANWEISUNG_ART_SPRUNG,
  SPF_IR_ANWEISUNG_ART_ADDITION,
  SPF_IR_ANWEISUNG_ART_SUBTRAKTION,
  SPF_IR_ANWEISUNG_ART_MULTIPLIKATION,
  SPF_IR_ANWEISUNG_ART_DIVISION,
  SPF_IR_ANWEISUNG_ART_AUFRUF,
  SPF_IR_ANWEISUNG_ART_GLEICH,
  SPF_IR_ANWEISUNG_ART_UNGLEICH,
  SPF_IR_ANWEISUNG_ART_KLEINER,
  SPF_IR_ANWEISUNG_ART_KLEINER_GLEICH,
  SPF_IR_ANWEISUNG_ART_GRÖSSER,
  SPF_IR_ANWEISUNG_ART_GRÖSSER_GLEICH,
  SPF_IR_ANWEISUNG_ART_NICHT,
  SPF_IR_ANWEISUNG_ART_UND,
  SPF_IR_ANWEISUNG_ART_ODER,
  SPF_IR_ANWEISUNG_ART_MINUS,
  SPF_IR_ANWEISUNG_ART_MARKIERUNG,
  SPF_IR_ANWEISUNG_ART_SPRUNG_B,
  SPF_IR_ANWEISUNG_ART_RES,
};

enum {
  SPF_IR_OPERAND_ART_VARIABLE = 1,
  SPF_IR_OPERAND_ART_KONSTANTE = 2,
};

enum {
  IR_LVALUE_ART_VARIABLE,
  IR_LVALUE_ART_INDEX,
  IR_LVALUE_ART_EIGENSCHAFT,
};

struct IR_operator_t {
  g32 art;
  BIS_text_t wert;
};

struct IR_anweisung_t {
  g32 art;
  BIS_text_t ziel;
  SEM_datentyp_t *datentyp;
  IR_operator_t *operatoren[2];
  BIS_text_t markierungen[2];
};

struct IR_routine_t {
  BIS_text_t name;
  BIS_Feld(IR_knoten_t *) rumpf;
};

struct IR_lvalue_t {
  g32 art;
  BIS_text_t basis;
  BIS_text_t eigenschaft;
  BIS_text_t index;
};

struct IR_knoten_t {
  g32 art;
  union {
    IR_anweisung_t *anweisung;
    IR_routine_t *routine;
  };
};

struct IR_transformator_t {
  BIS_speicher_t *speicher;
  g32 index;
  BIS_Feld(SEM_knoten_t *) knoten;
  BIS_Feld(IR_knoten_t *) ir_anweisungen;
  IR_knoten_t *aktuelle_routine;
};

IR_transformator_t *ir_transformator(BIS_speicher_t *speicher);
void ir_transformator_init(IR_transformator_t *transformator,
                           BIS_Feld(SEM_knoten_t *) knoten);
void ir_transformator_starten(BIS_speicher_t *speicher,
                              IR_transformator_t *transformator);

BIS_text_t ir_frische_variable(IR_transformator_t *t);
BIS_text_t ir_frische_markierung(IR_transformator_t *t);

IR_knoten_t *ir_knoten(BIS_speicher_t *speicher, g32 art);
IR_knoten_t *ir_routine(BIS_speicher_t *speicher, SEM_symbol_t *symbol);
IR_knoten_t *ir_anweisung(BIS_speicher_t *speicher, g32 art, BIS_text_t ziel,
                          SEM_datentyp_t *dt, IR_operator_t *op1,
                          IR_operator_t *op2);

IR_knoten_t *ir_load(BIS_speicher_t *speicher, BIS_text_t ziel,
                     BIS_text_t adresse);
IR_knoten_t *ir_store(BIS_speicher_t *speicher, BIS_text_t adresse,
                      BIS_text_t wert);

BIS_text_t emit_ausdruck(IR_transformator_t *t, Sem_Ausdruck *ausdruck,
                         IR_knoten_t *routine);
BIS_text_t emit_lvalue_adresse(IR_transformator_t *t, Sem_Ausdruck *ausdruck,
                               IR_knoten_t *routine);

void ir_transformator_deklaration_verarbeiten(BIS_speicher_t *speicher,
                                              IR_transformator_t *t,
                                              IR_knoten_t *routine,
                                              SEM_knoten_t *knoten);
void ir_transformator_anweisung_verarbeiten(BIS_speicher_t *speicher,
                                            IR_transformator_t *t,
                                            IR_knoten_t *routine,
                                            Sem_Anweisung *knoten);

void ir_ausgeben(BIS_feld_t anweisungen, FILE *ausgabe);

#endif
