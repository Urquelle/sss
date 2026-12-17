#ifndef SPF_EREIGNIS_H
#define SPF_EREIGNIS_H

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/glied.h"

struct SPF_schöpfer_t;
struct SPF_diagnostik_t;
struct SPF_meldung_t;
struct SEM_t;
struct SEM_datentyp_t;
struct SEM_symbol_t;
struct SPF_ir_modul_t;

typedef enum SPF_ereignis_antwort_e
{
    SPF_EREIGNIS_ANTWORT_WEITER     = 0,
    SPF_EREIGNIS_ANTWORT_VERBRAUCHT = 1,
    SPF_EREIGNIS_ANTWORT_ABBRECHEN  = 2,
} SPF_ereignis_antwort_e;

typedef enum SPF_ereignis_art_e
{
    SPF_EREIGNIS_ART_UNBEKANNT                  = 0,
    SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN       = 1,
    SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET        = 2,
    SPF_EREIGNIS_ART_GLIED_ERSTELLT             = 3,
    SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN    = 4,
    SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET     = 5,
    SPF_EREIGNIS_ART_SYNTAX_KNOTEN_ERSTELLT     = 6,
    SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN  = 7,
    SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET   = 8,
    SPF_EREIGNIS_ART_COMPTIME_BEGONNEN          = 9,
    SPF_EREIGNIS_ART_COMPTIME_BEENDET           = 10,
    SPF_EREIGNIS_ART_IR_GENERIERUNG_BEGONNEN    = 11,
    SPF_EREIGNIS_ART_IR_GENERIERUNG_BEENDET     = 12,
    SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEGONNEN    = 13,
    SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEENDET     = 14,
    SPF_EREIGNIS_ART_AUSFÜHRUNG_BEGONNEN        = 15,
    SPF_EREIGNIS_ART_AUSFÜHRUNG_BEENDET         = 16,
    SPF_EREIGNIS_ART_DIAGNOSE_GEMELDET          = 17,
    SPF_EREIGNIS_ART_QUELLTEXT_EINGESPEIST      = 18,
    SPF_EREIGNIS_ART_BACKEND_BEGONNEN           = 19,
    SPF_EREIGNIS_ART_BACKEND_BEENDET            = 20,
    SPF_EREIGNIS_ART_LINKEN_BEGONNEN            = 21,
    SPF_EREIGNIS_ART_LINKEN_BEENDET             = 22,
    // Statistik (k/workbench.md, Stufe 2a)
    SPF_EREIGNIS_ART_MODUL_GELADEN              = 23,
    SPF_EREIGNIS_ART_ROUTINE_GEPRÜFT            = 24,
    SPF_EREIGNIS_ART_ROUTINE_ERZEUGT            = 25,
    SPF_EREIGNIS_ART_DURCHLAUF                  = 26,
    SPF_EREIGNIS_ART_ROUTINE_ÜBERSETZT          = 27,
    // Deklarationen (k/workbench.md, Stufe 2b)
    SPF_EREIGNIS_ART_DEKLARATION                = 28,
} SPF_ereignis_art_e;

typedef struct SPF_ereignis_t           SPF_ereignis_t;
typedef struct SPF_ereignis_empfänger_t SPF_ereignis_empfänger_t;
typedef struct SPF_ereignis_puffer_t    SPF_ereignis_puffer_t;

#define SPF_EREIGNIS_VERARBEITEN_FN(Name) \
    SPF_ereignis_antwort_e (Name)(BIS_speicher_t* speicher, struct SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis, void* kontext)
typedef SPF_EREIGNIS_VERARBEITEN_FN(SPF_EreignisVerarbeitenFn);

struct SPF_ereignis_t
{
    n32 art;
    BIS_text_t quelle;
    n64 zeitstempel_ns;
    g32 faden; // Arbeiter des Pools, 0: der Faden, der den Bau führt
    struct SPF_diagnostik_t* diagnostik;

    union
    {
        struct
        {
            SPF_glied_t* glied;
        } glied_erstellt;

        struct
        {
            SYN_knoten_t* knoten;
        } syntax_knoten_erstellt;

        struct
        {
            SYN_asb_t* asb;
        } syntax;

        struct
        {
            struct SEM_t* semantik;
            SYN_asb_t* asb;
        } semantik;

        struct
        {
            SYN_asb_t* asb;
            struct SEM_t* semantik;
            w32 erfolgreich;
        } comptime;

        struct
        {
            struct SPF_ir_modul_t* modul;
            BIS_text_t pass_name;
        } ir;

        struct
        {
            BIS_text_t routine_name;
            w32 erfolgreich;
            g64 rückgabe_ganz;
        } ausführung;

        struct
        {
            struct SPF_meldung_t* meldung;
        } diagnose;

        struct
        {
            BIS_text_t pfad;        // aufgelöst; `quelle` ist der Name wie im Quelltext
            BIS_text_t verursacher; // die Datei mit dem `#lade` oder `#import`
            w32 importiert;         // `#import`, sonst `#lade`
        } modul;

        // Gemeinsam für ROUTINE_GEPRÜFT, ROUTINE_ERZEUGT, DURCHLAUF und ROUTINE_ÜBERSETZT;
        // `quelle` ist die Datei der Routine, sofern bekannt
        struct
        {
            BIS_text_t name;
            BIS_text_t pass;     // DURCHLAUF
            g32 zeile;           // ROUTINE_GEPRÜFT
            g32 blöcke;          // ROUTINE_ERZEUGT
            g32 befehle;         // ROUTINE_ERZEUGT, DURCHLAUF (nachher)
            g32 befehle_vorher;  // DURCHLAUF
            g32 komplexität;     // ROUTINE_ERZEUGT: McCabe
            g32 backend;         // ROUTINE_ÜBERSETZT: 0 VM, 1 x64
            n64 bytes;           // ROUTINE_ÜBERSETZT
            n64 dauer_ns;
        } routine;

        struct
        {
            BIS_text_t virtueller_name;
            BIS_text_t quelltext;
            g32 runde;
        } quelltext_eingespeist;

        // DEKLARATION (k/workbench.md, Stufe 2b): Deklaration auf oberster Ebene oder Methode
        struct
        {
            struct SEM_t* semantik;
            struct SEM_datentyp_t* datentyp;
            struct SEM_symbol_t* symbol;
            SYN_knoten_t* knoten;
            BIS_text_t name;
            g32 zeile;
            w32 generisch;
            w32 ist_methode;
        } deklaration;
    };
};

struct SPF_ereignis_empfänger_t
{
    n32 id;
    BIS_text_t name;
    SPF_EreignisVerarbeitenFn* EreignisVerarbeiten;
    void* kontext;
};

struct SPF_ereignis_puffer_t
{
    BIS_SegmentFeld(SPF_ereignis_t) ereignisse;
};

SPF_ereignis_t* spf_ereignis_erstellen(BIS_speicher_t* speicher);
void spf_ereignis_init(SPF_ereignis_t* ereignis, n32 art, BIS_text_t quelle);

SPF_ereignis_t* spf_ereignis_lex_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_lex_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_glied_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SPF_glied_t* glied);

SPF_ereignis_t* spf_ereignis_syntax_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle);
SPF_ereignis_t* spf_ereignis_syntax_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, SYN_asb_t* asb);
SPF_ereignis_t* spf_ereignis_syntax_knoten_erstellt(BIS_speicher_t* speicher, BIS_text_t quelle, SYN_knoten_t* knoten);

SPF_ereignis_t* spf_ereignis_semantik_analyse_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle, struct SEM_t* semantik, SYN_asb_t* asb);
SPF_ereignis_t* spf_ereignis_semantik_analyse_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, struct SEM_t* semantik, SYN_asb_t* asb);

SPF_ereignis_t* spf_ereignis_comptime_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle, SYN_asb_t* asb, struct SEM_t* semantik);
SPF_ereignis_t* spf_ereignis_comptime_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, SYN_asb_t* asb, struct SEM_t* semantik, w32 erfolgreich);

SPF_ereignis_t* spf_ereignis_ir_generierung_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle, struct SPF_ir_modul_t* modul);
SPF_ereignis_t* spf_ereignis_ir_generierung_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, struct SPF_ir_modul_t* modul);

SPF_ereignis_t* spf_ereignis_ir_optimierung_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle, struct SPF_ir_modul_t* modul, BIS_text_t pass_name);
SPF_ereignis_t* spf_ereignis_ir_optimierung_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, struct SPF_ir_modul_t* modul, BIS_text_t pass_name);

SPF_ereignis_t* spf_ereignis_ausführung_begonnen(BIS_speicher_t* speicher, BIS_text_t quelle, BIS_text_t routine_name);
SPF_ereignis_t* spf_ereignis_ausführung_beendet(BIS_speicher_t* speicher, BIS_text_t quelle, BIS_text_t routine_name, w32 erfolgreich, g64 rückgabe_ganz);

SPF_ereignis_t* spf_ereignis_diagnose_gemeldet(BIS_speicher_t* speicher, BIS_text_t quelle, struct SPF_meldung_t* meldung);
SPF_ereignis_t* spf_ereignis_quelltext_eingespeist(BIS_speicher_t* speicher, BIS_text_t virtueller_name, BIS_text_t quelltext, g32 runde);

// Thread-lokaler Ereignis-Puffer fuer parallele Worker-Stufen
void spf_ereignis_puffer_init(SPF_ereignis_puffer_t* puffer);
void spf_ereignis_puffer_hinzufügen(BIS_speicher_t* speicher, SPF_ereignis_puffer_t* puffer, SPF_ereignis_t ereignis);
void spf_ereignis_puffer_leeren(SPF_ereignis_puffer_t* puffer);

#endif
