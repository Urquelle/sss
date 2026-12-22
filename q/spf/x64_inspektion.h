#ifndef __SPF_X64_INSPEKTION_H__
#define __SPF_X64_INSPEKTION_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/ir.h"
#include "spf/x64_kodierer.h"
#include "spf/x64_objekt.h"

// Was ein Programm wie Visual Studio, gdb oder lldb über den Maschinencode wissen muss. Das x64-Backend schreibt beim
// Übersetzen mit; daraus werden die Abschnitte der Objektdatei: Abwicklungsdaten immer (Aufrufstapel), Zeilen,
// Variablen und Typen nur für `--inspektion`.

// Ein gesichertes Register liegt ab Codeversatz `ab` in [rbp - unter_rbp]
typedef struct SPF_x64_insp_sicherung_t
{
    SPF_x64_reg_e reg;
    g32 unter_rbp;
    n32 ab;
} SPF_x64_insp_sicherung_t;

typedef struct SPF_x64_insp_zeile_t
{
    n32 versatz;
    SPF_ir_ort_t ort;
} SPF_x64_insp_zeile_t;

// In [rbp - unter_rbp] steht die Adresse der Variablen, denn ihr Platz ist in der Rahmenarena der Laufzeit
typedef struct SPF_x64_insp_variable_t
{
    const SPF_ir_variable_t* ir;
    g32 unter_rbp;
    n32 von;
    n32 bis;
} SPF_x64_insp_variable_t;

typedef struct SPF_x64_insp_routine_t SPF_x64_insp_routine_t;
struct SPF_x64_insp_routine_t
{
    const SPF_ir_routine_t* ir; // NULL: Schale für Aufrufe aus C
    BIS_text_t symbol;
    n32 von;
    n32 bis;
    n32 rahmen_ab;  // RBP zeigt auf den Rahmen
    n32 prolog_ende;
    n32 rahmen_bis; // hinter `pop rbp`
    n32 ret_ende;
    BIS_SegmentFeld(SPF_x64_insp_sicherung_t) sicherungen;
    BIS_SegmentFeld(SPF_x64_insp_zeile_t) zeilen;
    BIS_SegmentFeld(SPF_x64_insp_variable_t) variablen;
};

typedef struct SPF_x64_inspektion_t SPF_x64_inspektion_t;
struct SPF_x64_inspektion_t
{
    w32 voll; // auch Zeilen, Variablen und Typen
    BIS_text_t natvis; // Ergebnis für Windows
    BIS_SegmentFeld(SPF_x64_insp_routine_t) routinen;
};

// Darstellung in Visual Studio; der Verknüpfer legt sie in die PDB. Je Variante kommt ein Eintrag dazu.
// Dasselbe für gdb und lldb: d/std/inspektion/darstellung.py
#define SPF_X64_INSPEKTION_NATVIS                                                                                     \
    "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n"                                                                     \
    "<AutoVisualizer xmlns=\"http://schemas.microsoft.com/vstudio/debugger/natvis/2010\">\n"                         \
    "<Type Name=\"Text\"><DisplayString>{daten,[länge]s8}</DisplayString>"                                            \
    "<StringView>daten,[länge]s8</StringView></Type>\n"                                                              \
    "<Type Name=\"Sicht&lt;*&gt;\"><DisplayString>{{ länge={länge} }}</DisplayString><Expand>"                        \
    "<ArrayItems><Size>länge</Size><ValuePointer>daten</ValuePointer></ArrayItems></Expand></Type>\n"                \
    "<Type Name=\"Liste&lt;*&gt;\"><DisplayString>{{ länge={länge} }}</DisplayString><Expand>"                        \
    "<ArrayItems><Size>länge</Size><ValuePointer>daten.Etwas</ValuePointer></ArrayItems></Expand></Type>\n"          \
    "<Type Name=\"Ring&lt;*&gt;\"><DisplayString>{{ länge={länge} }}</DisplayString><Expand><IndexListItems>"         \
    "<Size>länge</Size><ValueNode>daten.Etwas[(anfang + $i) % kapazität]</ValueNode></IndexListItems></Expand></Type>\n" \
    "<Type Name=\"Menge&lt;*&gt;\"><DisplayString>{{ länge={länge} }}</DisplayString><Expand><CustomListItems>"        \
    "<Variable Name=\"i\" InitialValue=\"0\"/><Size>länge</Size><Loop><Break Condition=\"i == tabelle.anzahl_plätze\"/>" \
    "<If Condition=\"tabelle.plätze.Etwas[i].abstand != 0\"><Item>tabelle.plätze.Etwas[i].schlüssel</Item></If>"     \
    "<Exec>i = i + 1</Exec></Loop></CustomListItems></Expand></Type>\n"                                             \
    "<Type Name=\"Tabelle&lt;*&gt;\"><DisplayString>{{ länge={länge} }}</DisplayString><Expand><CustomListItems>"      \
    "<Variable Name=\"i\" InitialValue=\"0\"/><Size>länge</Size><Loop><Break Condition=\"i == anzahl_plätze\"/>"    \
    "<If Condition=\"plätze.Etwas[i].abstand != 0\"><Item Name=\"[{plätze.Etwas[i].schlüssel}]\">"                   \
    "plätze.Etwas[i].wert</Item></If><Exec>i = i + 1</Exec></Loop></CustomListItems></Expand></Type>\n"

// Baut die Abschnitte zu `insp`; `global_versätze` je Eintrag in modul->globale (.bss)
void spf_x64_inspektion_abschnitte(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_x64_ziel_e ziel,
    SPF_x64_inspektion_t* insp,
    const n32* global_versätze,
    n32 text_größe,
    SPF_x64_objekt_eingabe_t* eingabe);

#endif
