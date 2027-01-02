#ifndef __SPF_IR_H__
#define __SPF_IR_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/tabelle.h"
#include "bis/text.h"
#include "spf/datentyp.h"
#include "spf/diagnostik.h"
#include "spf/quelle.h"

#include <stdio.h>

#define SPF_IR_WERT_UNGÜLTIG  ((g32)-1)
#define SPF_IR_BLOCK_UNGÜLTIG ((g32)-1)
#define SPF_IR_ROUTINE_UNGÜLTIG ((g32)-1)

typedef enum SPF_sicherheits_modus_e
{
    SPF_SICHERHEIT_DEBUG = 0,
    SPF_SICHERHEIT_RELEASE_SICHER = 1,
    SPF_SICHERHEIT_RELEASE_SCHNELL = 2,
    SPF_SICHERHEIT_RELEASE_KLEIN = 3,
} SPF_sicherheits_modus_e;

typedef enum SPF_ir_typ_e
{
    SPF_IR_TYP_EINHEIT = 0,
    SPF_IR_TYP_BOOL,
    SPF_IR_TYP_G8,
    SPF_IR_TYP_G16,
    SPF_IR_TYP_G32,
    SPF_IR_TYP_G64,
    SPF_IR_TYP_N8,
    SPF_IR_TYP_N16,
    SPF_IR_TYP_N32,
    SPF_IR_TYP_N64,
    SPF_IR_TYP_D32,
    SPF_IR_TYP_D64,
    SPF_IR_TYP_ZEIGER,
    SPF_IR_TYP_TEXT,
    SPF_IR_TYP_G128,
    SPF_IR_TYP_N128,
    // Bündel (k/bündel.md): je Bahntyp eine Form zu 16 Byte, in der Reihenfolge G8 bis D64. Eine Maske ist die
    // vorzeichenlose Form, deren Bahnen ganz aus Einsen oder ganz aus Nullen bestehen.
    SPF_IR_TYP_G8X16,
    SPF_IR_TYP_G16X8,
    SPF_IR_TYP_G32X4,
    SPF_IR_TYP_G64X2,
    SPF_IR_TYP_N8X16,
    SPF_IR_TYP_N16X8,
    SPF_IR_TYP_N32X4,
    SPF_IR_TYP_N64X2,
    SPF_IR_TYP_D32X4,
    SPF_IR_TYP_D64X2,
    // Dieselben Formen zu 32 Byte. Es gibt sie nur bis zum Backend: spf_ir_breite_bündel_teilen lässt sie nur in
    // Routinen mit `#prozessor /Avx2` stehen, und nie in Parametern, Argumenten und Rückgaben.
    SPF_IR_TYP_G8X32,
    SPF_IR_TYP_G16X16,
    SPF_IR_TYP_G32X8,
    SPF_IR_TYP_G64X4,
    SPF_IR_TYP_N8X32,
    SPF_IR_TYP_N16X16,
    SPF_IR_TYP_N32X8,
    SPF_IR_TYP_N64X4,
    SPF_IR_TYP_D32X8,
    SPF_IR_TYP_D64X4,
} SPF_ir_typ_e;

typedef enum SPF_ir_op_e
{
    SPF_IR_OP_UNGÜLTIG = 0,

    // Konstanten & Parameter
    SPF_IR_OP_KONST_GANZ,
    SPF_IR_OP_KONST_DEZIMAL,
    SPF_IR_OP_KONST_BOOL,
    SPF_IR_OP_KONST_TEXT,
    SPF_IR_OP_KONST_NICHTS,
    SPF_IR_OP_PARAMETER,

    // Arithmetik (Ganzzahl & Dezimal nach Typ)
    SPF_IR_OP_ADD,
    SPF_IR_OP_SUB,
    SPF_IR_OP_MUL,
    SPF_IR_OP_DIV,
    SPF_IR_OP_MOD,
    SPF_IR_OP_NEG,
    SPF_IR_OP_ADD_UMBRUCH,
    SPF_IR_OP_SUB_UMBRUCH,
    SPF_IR_OP_MUL_UMBRUCH,

    // Vergleiche (Ergebnis immer SPF_IR_TYP_BOOL)
    SPF_IR_OP_GLEICH,
    SPF_IR_OP_UNGLEICH,
    SPF_IR_OP_KLEINER,
    SPF_IR_OP_KLEINER_GLEICH,
    SPF_IR_OP_GRÖSSER,
    SPF_IR_OP_GRÖSSER_GLEICH,

    // Logik & Bitoperationen
    SPF_IR_OP_NICHT,
    SPF_IR_OP_BIT_NICHT,
    SPF_IR_OP_BIT_UND,
    SPF_IR_OP_BIT_ODER,
    SPF_IR_OP_BIT_XOR,
    SPF_IR_OP_SCHIEBEN_LINKS,
    SPF_IR_OP_SCHIEBEN_RECHTS,

    // Typkonvertierung & SSA-Kopie
    SPF_IR_OP_WANDELN,
    SPF_IR_OP_KOPIE,

    // Speicher (Frame-Alloka, Globale, Aggregate, Zeiger)
    SPF_IR_OP_ALLOKA,
    SPF_IR_OP_GLOBAL_ADRESSE,
    SPF_IR_OP_VTABLE_ADRESSE,
    SPF_IR_OP_ROUTINE_ADRESSE, // Routinenwert: ganz_wert = Routine-Index
    SPF_IR_OP_RÜCKRUF_ADRESSE, // C-Funktionszeiger auf einen Einstieg, der die Routine `ganz_wert` als Callback ruft (k/ffi.md 5.5)
    SPF_IR_OP_ADRESSE_VERSATZ,
    SPF_IR_OP_ADRESSE_INDEX,
    SPF_IR_OP_LADEN,
    SPF_IR_OP_SPEICHERN,
    SPF_IR_OP_KOPIEREN,
    SPF_IR_OP_NULLEN,       // op1 = Adresse, ganz_wert = Bytegröße
    SPF_IR_OP_SPEICHER_KOPIEREN,    // op1 = Ziel, op2 = Quelle, Argument 0 = Bytegröße (memmove)
    SPF_IR_OP_SPEICHER_SETZEN,      // op1 = Ziel, op2 = Bytewert, Argument 0 = Bytegröße (memset)
    SPF_IR_OP_SPEICHER_VERGLEICHEN, // op1 = A, op2 = B, Argument 0 = Bytegröße -> G32 (-1, 0, 1)
    SPF_IR_OP_MATHE,                // op1 = x, op2 = y (nur zweistellig), ganz_wert = SPF_mathe_e; D32/D64

    // Atomar, sequentiell konsistent: op1 = Adresse, op2 = Wert bzw. erwarteter Wert
    SPF_IR_OP_ATOMAR_LADEN,
    SPF_IR_OP_ATOMAR_SPEICHERN,
    SPF_IR_OP_ATOMAR_ADDIEREN,      // liefert den alten Wert
    SPF_IR_OP_ATOMAR_TAUSCHEN,      // liefert den alten Wert
    SPF_IR_OP_ATOMAR_TAUSCHEN_WENN, // Argument 0 = neuer Wert; liefert den alten Wert

    SPF_IR_OP_FADEN_STARTEN,        // op1 = Routinenwert, op2 = Daten, Argument 0 = Stapelgröße; liefert die Kennung
    SPF_IR_OP_FADEN_WARTEN,         // op1 = Kennung
    SPF_IR_OP_FADEN_LOSLÖSEN,       // op1 = Kennung
    SPF_IR_OP_FASER_STARTEN,        // wie FADEN_STARTEN; liefert 0, wenn es nicht geht
    SPF_IR_OP_FASER_NACHGEBEN,      // lässt andere Fasern an die Reihe
    SPF_IR_OP_ADRESSE_WARTEN,       // op1 = Adresse, op2 = erwarteter Wert dort (N64), Argument 0 = Nanosekunden (G64, < 0: ohne Ende); 0: Zeit um
    SPF_IR_OP_ADRESSE_WECKEN,       // op1 = Adresse, op2 = höchstens so viele
    SPF_IR_OP_FASER_DIENST,         // op1 = SSS_FASER_DIENST_… (rt/sss_faser.h), op2 = Argument, beide N64; liefert N64
    SPF_IR_OP_LECK_MELDEN,          // op1 = offene Blöcke, op2 = doppelte Freigaben (nur wenn ungleich 0)
    SPF_IR_OP_WERKBANK,             // Ruf in den Ersteller (nur VM): ganz_wert = SPF_werkbank_ruf_e, alles in den Argumenten

    // Aufruf & I/O & Umgebung
    SPF_IR_OP_AUFRUF,
    SPF_IR_OP_AUFRUF_INDIREKT,
    SPF_IR_OP_ERGEBNIS,
    SPF_IR_OP_AUSGABE,
    SPF_IR_OP_UMGEBUNG_LADEN,
    SPF_IR_OP_UMGEBUNG_SETZEN,
    SPF_IR_OP_UMGEBUNG_MERKEN, // op1 = umgebung: die Laufzeit merkt sie sich für Callbacks dieses Fadens

    // Texte: Ein Text-Wert ist wie `[]N8` ein Verbund { daten | [*]N8; länge | N64 }; in Registern
    // steht seine Adresse. KONST_TEXT liefert die eines unveränderlichen Verbunds aus dem Textpool.
    SPF_IR_OP_TEXT_VERGLEICHEN, // op1 = Adresse A, op2 = Adresse B -> G32 (-1, 0, 1), byteweise
    // PANIK: Meldung ist der Text an op1, sonst die Nummer `ganz_wert` im Textpool.
    // ganz_hoch = 1: schon von umgebung/panik_steuerung gemeldet, ohne eigene Meldung beenden

    // Terminatoren (immer genau einer am Blockende)
    SPF_IR_OP_SPRUNG,
    SPF_IR_OP_VERZWEIGUNG,
    SPF_IR_OP_RÜCKGABE,
    SPF_IR_OP_PANIK,
    SPF_IR_OP_PROGRAMM_ARGUMENTE,   // op1 = Ziel, op2 = Platz; liefert die Bytes der VM-Argumente, nativ 0
    SPF_IR_OP_PROTOKOLL_ZEILE,      // op1 = Stufe, op2 = Nachricht (Texte): Zeile auf die Fehlerausgabe

    // Bündel. Rechnen, Vergleiche (Ergebnis: Maske), BIT_…, SCHIEBEN_… (op2 = eine Weite für alle Bahnen), LADEN,
    // SPEICHERN, MATHE und WANDELN (nur G32X4 <-> D32X4) gelten mit einem Bündeltyp je Bahn. Bei 32 Byte gilt, was
    // in ganz_wert und ganz_hoch steht, für jede Hälfte; BAHN_LESEN und BAHN_SETZEN gibt es dort nicht. Hinzu kommen:
    SPF_IR_OP_KONST_BÜNDEL,         // die 16 Byte in ganz_wert und ganz_hoch
    SPF_IR_OP_BÜNDEL_ALLE,          // op1 = Zahl für jede Bahn
    SPF_IR_OP_BÜNDEL_BAHN_LESEN,    // op1 = Bündel, ganz_wert = Bahn
    SPF_IR_OP_BÜNDEL_BAHN_SETZEN,   // op1 = Bündel, op2 = Zahl, ganz_wert = Bahn
    SPF_IR_OP_BÜNDEL_WÄHLEN,        // op1 = Maske, op2 = wo sie wahr ist, Argument 0 = wo nicht
    SPF_IR_OP_BÜNDEL_BITS,          // op1 = Maske, ganz_wert = SPF_bündel_frage_e; N32 bzw. N64
    SPF_IR_OP_BÜNDEL_ORDNEN,        // op1 = Bündel, ganz_wert/ganz_hoch = je Byte die Quellstelle, über 15 eine 0
    SPF_IR_OP_BÜNDEL_RECHNEN,       // op1, op2 = Bündel, ganz_wert = SPF_bündel_rechnung_e
    SPF_IR_OP_BÜNDEL_FÜGEN,         // op1 = untere, op2 = obere Hälfte eines Bündels zu 32 Byte
    SPF_IR_OP_BÜNDEL_HÄLFTE,        // op1 = Bündel zu 32 Byte, ganz_wert = 0 untere, 1 obere Hälfte
    // Ob der Prozessor die Stufe ganz_wert (SPF_prozessor_stufe_e) kann. ganz_hoch = 1: Prüfung am Eintritt einer
    // Routine, die sie voraussetzt
    SPF_IR_OP_PROZESSOR_KANN,
    // Schreibt die laufenden Aufrufe ab op1, je 48 Byte: Text Routine, Text Datei, N32 Zeile, N32 Spalte und 8 Byte
    // Füllung (Texte sind auf 16 ausgerichtet). op2 = Platz in Stück; liefert, wie viele es sind
    SPF_IR_OP_STAPELVERLAUF,
    // Ohne Sprung: op1 = Bedingung, op2 = wenn sie wahr ist, Argument 0 = wenn nicht; ganze Zahlen und Bool. Entsteht
    // erst im x64-Backend (spf_opt_routine_sprünge_ersetzen) und steht nie in einem Modul
    SPF_IR_OP_WÄHLEN,
} SPF_ir_op_e;

// Was SPF_IR_OP_BÜNDEL_BITS über eine Maske sagt
typedef enum SPF_bündel_frage_e
{
    SPF_BÜNDEL_BITS,   // Bit i = Bahn i
    SPF_BÜNDEL_ANZAHL,
    SPF_BÜNDEL_ERSTE,  // Zahl der Bahnen, wenn keine wahr ist
} SPF_bündel_frage_e;

// Rechnungen von SPF_IR_OP_BÜNDEL_RECHNEN; ab BETRAG einstellig
typedef enum SPF_bündel_rechnung_e
{
    SPF_BÜNDEL_MIN,
    SPF_BÜNDEL_MAX,
    SPF_BÜNDEL_ADDIERE_GESÄTTIGT,
    SPF_BÜNDEL_SUBTRAHIERE_GESÄTTIGT,
    SPF_BÜNDEL_MITTEL,
    SPF_BÜNDEL_MAL_HOCH,
    SPF_BÜNDEL_MAL_PAARE,
    SPF_BÜNDEL_VERZAHNEN_UNTEN,
    SPF_BÜNDEL_VERZAHNEN_OBEN,
    SPF_BÜNDEL_TAFEL,
    SPF_BÜNDEL_VERENGEN,       // doppelt so breite Quellen
    SPF_BÜNDEL_BETRAG,         // nur ganze Zahlen; sonst SPF_MATHE_ABS
    SPF_BÜNDEL_ERWEITERN_UNTEN,
    SPF_BÜNDEL_ERWEITERN_OBEN,
    SPF_BÜNDEL_UMDEUTEN,       // dieselben Bits
} SPF_bündel_rechnung_e;

// Befehle über den Grundstock hinaus, `#prozessor /Avx2`; ab 1 in der Reihenfolge von `Prozessor` in std/bündel
typedef enum SPF_prozessor_stufe_e
{
    SPF_PROZESSOR_GRUND,
    SPF_PROZESSOR_AVX2,
} SPF_prozessor_stufe_e;

// Ein Bündel zu 16 Byte
typedef union SPF_ir_bündel_t
{
    n64 teil[2];
    n8 bytes[16];
} SPF_ir_bündel_t;

// Funktionen von SPF_IR_OP_MATHE; ab SPF_MATHE_ATAN2 zweistellig
typedef enum SPF_mathe_e
{
    SPF_MATHE_WURZEL,
    SPF_MATHE_SIN,
    SPF_MATHE_KOS,
    SPF_MATHE_TAN,
    SPF_MATHE_ASIN,
    SPF_MATHE_AKOS,
    SPF_MATHE_ATAN,
    SPF_MATHE_EXP,
    SPF_MATHE_LOG,
    SPF_MATHE_LOG2,
    SPF_MATHE_LOG10,
    SPF_MATHE_BODEN,
    SPF_MATHE_DECKE,
    SPF_MATHE_RUNDE,
    SPF_MATHE_ABS,
    SPF_MATHE_ATAN2,
    SPF_MATHE_POTENZ,
    SPF_MATHE_ANZAHL,
} SPF_mathe_e;

typedef struct SPF_ir_anweisung_t SPF_ir_anweisung_t;
typedef struct SPF_ir_block_t     SPF_ir_block_t;
typedef struct SPF_ir_routine_t   SPF_ir_routine_t;
typedef struct SPF_ir_global_t    SPF_ir_global_t;
typedef struct SPF_ir_vtable_t    SPF_ir_vtable_t;
typedef struct SPF_ir_modul_t     SPF_ir_modul_t;

// Stelle im Quelltext; Zeile und Spalte liefert spf_ir_ort_auflösen
typedef struct SPF_ir_ort_t
{
    g32 quelle;  // Index in SPF_ir_modul_t.quellen + 1, 0 = ohne Quellstelle
    g32 versatz; // Bytes ab Anfang der Datei
} SPF_ir_ort_t;

struct SPF_ir_anweisung_t
{
    SPF_ir_op_e op;
    SPF_ir_typ_e typ;
    g32 ziel;            // SSA-Wert-ID oder SPF_IR_WERT_UNGÜLTIG
    g32 op1;             // Operanden-Wert-ID oder SPF_IR_WERT_UNGÜLTIG
    g32 op2;             // Operanden-Wert-ID oder SPF_IR_WERT_UNGÜLTIG
    n32 breite_ergebnisse; // AUFRUF_INDIREKT: Bit k = Ergebnis k ist ein Bündel zu 32 Byte

    g64 ganz_wert;       // Konstante, Bytegröße, Versatz, Stride, Parameter-/Global-/Text-/Routine-Index
    g64 ganz_hoch;       // obere 64 Bit einer 128-Bit-Ganzzahlkonstante; AUFRUF_INDIREKT: rückgabe_bytes der Ziele
    d64 dezimal_wert;    // Gleitkommakonstante

    g32 block_dann;      // Sprungziel / Dann-Block
    g32 block_sonst;     // Sonst-Block bei VERZWEIGUNG

    g32 arg_start;       // Startindex in routine->aufruf_argumente (AUFRUF / RÜCKGABE / SPRUNG / VERZWEIGUNG-Dann)
    g32 arg_anzahl;      // Anzahl Argumente
    g32 sonst_arg_start; // Startindex in routine->aufruf_argumente fuer VERZWEIGUNG-Sonst
    g32 sonst_arg_anzahl;// Anzahl Argumente fuer VERZWEIGUNG-Sonst
    w32 standard_wirt;   // VTABLE_ADRESSE aus dem Anfangswert von umgebung/speicherwirt
    // LADEN, SPEICHERN: Der Speicher gehört `typ`. Ein ebenso markierter Zugriff mit einer Zahl anderer Art oder Breite
    // trifft ihn nicht (spf_ir_zugriffe_getrennt). unwahr: Über den Typ ist nichts bekannt
    w32 typ_trennt;
    g32 panik_routine;   // Rechnen: Routine-ID + 1, die statt der festen Falle gerufen wird (Parameter: Grund)
    // Aufrufe und Fallen, für ein Profil alle: Index in SPF_ir_modul_t.rufstellen + 1; 0: im Stapelverlauf unsichtbar
    g32 rufstelle;
    SPF_ir_ort_t ort;    // Anfang der Anweisung oder des Ausdrucks, aus dem sie entstand
};

// Eine lokale Variable oder ein Parameter, für den Inspektor
typedef struct SPF_ir_variable_t
{
    BIS_text_t name;
    struct SEM_datentyp_t* datentyp;
    g32 adresse;         // SSA-Wert mit der Adresse ihres Platzes; UNGÜLTIG: der Optimierer hat ihn aufgelöst
    w32 ist_parameter;
    // Gültig für Anweisungen, deren Ort in [von, bis) dieser Quelle liegt; bei gleichem Namen gilt die innerste
    g32 quelle;          // wie SPF_ir_ort_t.quelle
    g32 von;
    g32 bis;
} SPF_ir_variable_t;

typedef struct SPF_ir_signatur_t
{
    SPF_ir_typ_e rückgabe_typ;
    BIS_SegmentFeld(SPF_ir_typ_e) rückgabe_typen;
    BIS_SegmentFeld(SPF_ir_typ_e) parameter_typen;
} SPF_ir_signatur_t;

struct SPF_ir_block_t
{
    g32 id;
    BIS_text_t name;
    BIS_SegmentFeld(g32) parameter;
    BIS_SegmentFeld(SPF_ir_anweisung_t) anweisungen;
    BIS_SegmentFeld(g32) vorgänger;
    BIS_SegmentFeld(g32) nachfolger;
    w32 abgeschlossen;
};

struct SPF_ir_routine_t
{
    w32 liest_standardwirt; // liest speicherwirt oder temp_speicherwirt der umgebung
    g32 id;
    BIS_text_t name;
    SPF_ir_typ_e rückgabe_typ;
    g64 rückgabe_bytes;     // Größe des Verbunds, dessen Adresse die Routine liefert; 0: keiner, unbekannt oder mehrere Werte
    BIS_SegmentFeld(SPF_ir_typ_e) rückgabe_typen;
    BIS_SegmentFeld(SPF_ir_typ_e) parameter_typen;
    // Von spf_ir_breite_bündel_teilen: Die Signatur nennt jetzt Hälften, `ganz` ist die aus dem Quelltext
    struct SPF_ir_signatur_t* ganz; // sonst NULL
    w32 aufrufe_geteilt;    // auch ihre Aufrufe übergeben schon Hälften
    w32 hatte_breite_werte; // ein Wert war einmal ein Bündel zu 32 Byte; sonst spart sich der Teiler die Suche
    SPF_prozessor_stufe_e prozessor; // `#prozessor /…`: was die Routine voraussetzt
    BIS_SegmentFeld(BIS_text_t) parameter_namen;
    BIS_SegmentFeld(SPF_ir_block_t) blöcke;
    BIS_SegmentFeld(SPF_ir_typ_e) wert_typen;
    BIS_SegmentFeld(g32) aufruf_argumente;
    BIS_SegmentFeld(SPF_ir_variable_t) variablen;
    SPF_ir_ort_t ort;       // Deklaration; ohne Quellstelle bei erzeugten Routinen
    g32 nächste_wert_id;
    w32 ist_fremd;          // externe C-Routine: nur Signatur, keine Blöcke
    w32 ist_c_variadisch;   // externe C-Routine mit `...`: Aufrufe dürfen mehr Argumente als parameter_typen haben
    w32 ist_c_zeiger;       // externe Signatur ohne Symbol (`fremd (…)`): die Adresse ist op1 des AUFRUFs
    // Schablonen als Wert (k/ffi.md 5.4), nur externe Routinen: Der Senker hat sie schon in Skalare zerlegt.
    BIS_SegmentFeld(w32) parameter_stapel; // je Parameter: geht immer auf den Stapel (SysV: ganze Schablone im Speicher)
    g32 fremd_rückgabe_anzahl;   // 1 oder 2: eine Schablone kommt in so vielen Achtbyte-Registern zurück
    n8 fremd_rückgabe_klassen[2]; // je Achtbyte: 1 = INTEGER (RAX, dann RDX), 2 = SSE (XMM0, dann XMM1)
    BIS_text_t fremd_symbol;
    g32 fremd_bibliothek;   // externe Routine: Index in SPF_ir_modul_t.bibliotheken, sonst -1
    w32 ist_export;         // `#export` (k/ffi.md 5.6): C-ABI-Einstieg mit Symbol `export_symbol`
    BIS_text_t export_symbol;
    SPF_spanne_t export_spanne;
    BIS_SegmentFeld(w32) parameter_nische; // je Parameter: Option[*T] (SSS: Zeiger auf Slot, C: direkter Zeiger)
    w32 rückgabe_ist_nische;               // Rückgabe ist Option[*T] (SSS: Zeiger auf Slot, C: direkter Zeiger)
    // Statistik für Werkbank-Ereignisse (k/workbench.md), nur gemessen, wenn jemand zuhört
    n64 senken_ns;
    n64 backend_ns;
    n64 backend_bytes;
};

// Eine zu bindende Bibliothek: Grundname oder Pfad samt deklarierender Quelldatei
typedef struct SPF_ir_bibliothek_t
{
    BIS_text_t name;
    BIS_text_t quelldatei;
} SPF_ir_bibliothek_t;

// Ein Quelltext, auf den Orte zeigen
typedef struct SPF_ir_quelle_t
{
    BIS_text_t name;
    BIS_text_t inhalt;
    SPF_quelle_zeiger_t zeiger; // Zwischenspeicher von spf_ir_ort_auflösen
    const SPF_quelle_t* verweis; // für Spannen in Meldungen zu einem Ort
} SPF_ir_quelle_t;

struct SPF_ir_global_t
{
    g32 id;
    BIS_text_t name;
    SPF_ir_typ_e typ;
    g64 byte_größe;
    g64 ausrichtung;
    struct SEM_datentyp_t* datentyp; // NULL: vom Ersteller angelegt
    BIS_text_t modul; // Schlüssel des Moduls, leer: Hauptprogramm. Namen sind nur je Modul eindeutig
    w32 ist_symbol; // ein `Selbst/Symbol`
    const struct SYN_knoten_t* symbol_deklaration; // die Routine, die es beschreibt, sonst NULL (für `Rumpf`)
};

struct SPF_ir_vtable_t
{
    g32 id;
    BIS_text_t name;
    BIS_SegmentFeld(g32) methoden_ids;
    // Dahinter die Adressen der Tabellen der Oberverträge von `vertrag` für denselben Typ (`ober_tabellen`), als IDs; -1: leer
    BIS_SegmentFeld(g32) ober_ids;
    // Für wen sie gilt: gleich benannte Typen verschiedener Module haben eigene Tabellen
    struct SEM_datentyp_t* typ;
    struct SEM_datentyp_t* vertrag;
};

#define SPF_IR_RUFSTELLE_NUR_PROFIL (-2)

// Ein Aufruf, wie ihn der Stapelverlauf nennt
typedef struct SPF_ir_rufstelle_t
{
    // Nummer im Textpool; -1: Was darüber liegt, gehört nicht zum Verlauf (std/kern.sss meldet eine Panik)
    g32 routine; // SPF_IR_RUFSTELLE_NUR_PROFIL: Der Verlauf übergeht sie
    g32 datei;   // Nummer im Textpool
    g32 zeile;
    g32 spalte;
    g32 außen;   // Index + 1 der Stelle, an der die Routine eingebettet ist; 0: Sie hat ihren eigenen Rahmen
} SPF_ir_rufstelle_t;

struct SPF_ir_modul_t
{
    BIS_SegmentFeld(SPF_ir_routine_t) routinen;
    BIS_tabelle_t* routinen_nach_name;
    BIS_SegmentFeld(SPF_ir_global_t) globale;
    BIS_tabelle_t* globale_nach_name;
    BIS_SegmentFeld(SPF_ir_vtable_t) vtables;
    BIS_tabelle_t* vtables_nach_name;
    BIS_SegmentFeld(BIS_text_t) texte;
    BIS_SegmentFeld(n8) texte_binär;
    BIS_tabelle_t* texte_index;
    BIS_SegmentFeld(SPF_ir_bibliothek_t) bibliotheken;
    BIS_SegmentFeld(SPF_ir_quelle_t) quellen;
    BIS_SegmentFeld(SPF_ir_rufstelle_t) rufstellen; // leer, wenn niemand `Stapelverlauf` ruft
    // Mit `profil` (spf_ir_profil_vorbereiten) hat jede Anweisung eine Rufstelle, auch nach dem Einbetten;
    // `rufstelle_routinen` nennt dazu die Routine aus dem Quelltext
    w32 profil;
    BIS_SegmentFeld(g32) rufstelle_routinen;
    g32 haupt_routine_id;
    g32 init_routine_id;
    SPF_sicherheits_modus_e sicherheits_modus;
    w32 inspektion; // `--inspektion`: das native Programm bekommt Zeilen, Variablen und Typen mit
    BIS_text_t inspektion_skript; // Darstellung für gdb (std/inspektion/darstellung.py); leer: ohne
    g64 umgebung_größe;
    struct SPF_selbst_schema_t* selbst_schema; // Aufbau von std/selbst (für Werkbänke)
};

SPF_ir_modul_t* spf_ir_modul_erstellen(BIS_speicher_t* speicher);
void spf_ir_modul_init(BIS_speicher_t* speicher, SPF_ir_modul_t* modul);

SPF_ir_typ_e spf_ir_typ_von_datentyp(SEM_datentyp_t* dt);
g64 spf_ir_typ_byte_größe(SPF_ir_typ_e typ);
// Bringt eine Ganzzahl in die Form, in der VM, JIT und x64 den Typ in 64 Bit halten: auf die Breite des
// Typs gekürzt, dann mit Vorzeichen oder Nullen erweitert. Andere Typen bleiben, wie sie sind
g64 spf_ir_ganz_kürzen(g64 wert, SPF_ir_typ_e typ);
// a : b bzw. mit `rest` a % b für Typen mit Vorzeichen, b ≠ 0. Kleinste Zahl : -1 bricht um, der Rest ist 0
g64 spf_ir_ganz_teilen(g64 a, g64 b, w32 rest, SPF_ir_typ_e typ);
w32 spf_ir_typ_ist_128(SPF_ir_typ_e typ);
w32 spf_ir_typ_ist_ganzzahl(SPF_ir_typ_e typ);
// Meinen zwei Zugriffe, beide mit `typ_trennt`, sicher verschiedenen Speicher? G64 und N64 teilen sich ihren, N8, G8 und
// Bool dürfen überall hin
w32 spf_ir_zugriffe_getrennt(SPF_ir_typ_e a, SPF_ir_typ_e b);
w32 spf_ir_typ_ist_vorzeichenlos(SPF_ir_typ_e typ);
w32 spf_ir_typ_ist_dezimal(SPF_ir_typ_e typ);
w32 spf_ir_op_ist_terminator(SPF_ir_op_e op);

w32 spf_ir_typ_ist_bündel(SPF_ir_typ_e typ);            // 16 oder 32 Byte
w32 spf_ir_typ_ist_breites_bündel(SPF_ir_typ_e typ);    // 32 Byte
SPF_ir_typ_e spf_ir_typ_hälfte(SPF_ir_typ_e typ);       // 32 Byte -> 16 Byte mit denselben Bahnen; andere bleiben
SPF_ir_typ_e spf_ir_typ_bahn(SPF_ir_typ_e typ);         // Zahlentyp einer Bahn; andere Typen bleiben
SPF_ir_typ_e spf_ir_typ_bündel_von(SPF_ir_typ_e bahn, g64 bytes);
g32 spf_ir_typ_bahnen(SPF_ir_typ_e typ);
SPF_ir_typ_e spf_ir_typ_maske(SPF_ir_typ_e typ);        // Typ eines Vergleichs zweier Bündel vom Typ `typ`
// Bahnen als Ganzzahl (in der Form von spf_ir_ganz_kürzen) oder Kommazahl; `bahn` ist der Zahlentyp
g64 spf_ir_bündel_bahn_ganz(const SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i);
void spf_ir_bündel_bahn_ganz_setzen(SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i, g64 zahl);
d64 spf_ir_bündel_bahn_dezimal(const SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i);
void spf_ir_bündel_bahn_dezimal_setzen(SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i, d64 zahl);
n32 spf_ir_bündel_bits(const SPF_ir_bündel_t* maske, SPF_ir_typ_e typ);
n64 spf_ir_bündel_bits_auswerten(const SPF_ir_bündel_t* maske, SPF_ir_typ_e typ, g64 frage); // SPF_bündel_frage_e
// Die Funktionen hier unten nehmen nur Bündel zu 16 Byte. Jede Operation, die aus Bündeln vom Typ `quelle` ein Bündel vom Typ `typ` macht. `zahl` ist die Weite beim Schieben,
// sonst ganz_wert; das Muster von ORDNEN steht in `b`. false: ADD, SUB oder
// MUL läuft über, DIV teilt durch 0
w32 spf_ir_bündel_rechnen(
    SPF_ir_op_e op,
    SPF_ir_typ_e typ,
    SPF_ir_typ_e quelle,
    g64 zahl,
    const SPF_ir_bündel_t* a,
    const SPF_ir_bündel_t* b,
    const SPF_ir_bündel_t* c,
    SPF_ir_bündel_t* erg);

// Teilt Bündel zu 32 Byte in den Routinen ab Nummer `ab` in Hälften: in Parametern, Argumenten und Rückgaben immer,
// darin gerechnet wird mit 32 Byte nur noch in Routinen, die mindestens `stufe` voraussetzen dürfen (ohne:
// SPF_PROZESSOR_GRUND). Ändert das Modul; ein zweiter Aufruf findet nichts mehr. true: es gab etwas zu teilen
w32 spf_ir_breite_bündel_teilen(
    BIS_speicher_t* speicher, SPF_ir_modul_t* modul, n64 ab, SPF_prozessor_stufe_e stufe);

// Die Signatur aus dem Quelltext, auch wenn die Routine schon geteilt ist
SPF_ir_typ_e spf_ir_routine_rückgabe(const SPF_ir_routine_t* r);
n64 spf_ir_routine_parameter_anzahl(const SPF_ir_routine_t* r);
SPF_ir_typ_e spf_ir_routine_parameter(const SPF_ir_routine_t* r, n64 nummer);

// Ob sie die Adresse von errno liefert. Die gehört dem Faden, bis zu ihrer Benutzung darf eine Faser ihn nicht wechseln
w32 spf_ir_liefert_fehlerstelle(const SPF_ir_routine_t* routine);
// Ob sie eine solche Routine ruft oder eine Hülle darum, die den Zeiger weiterreicht
w32 spf_ir_holt_fehlerstelle(const SPF_ir_modul_t* modul, const SPF_ir_routine_t* routine);
w32 spf_ir_startet_fasern(const SPF_ir_modul_t* modul);
// Zyklomatische Komplexität nach McCabe: Verzweigungen der erreichbaren Blöcke + 1
g32 spf_ir_routine_komplexität(SPF_ir_routine_t* routine);
g32 spf_ir_routine_befehle(SPF_ir_routine_t* routine);
const char* spf_ir_typ_name(SPF_ir_typ_e typ);
const char* spf_ir_op_name(SPF_ir_op_e op);

SPF_ir_routine_t* spf_ir_routine_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    BIS_text_t name,
    SPF_ir_typ_e rückgabe_typ);

SPF_ir_routine_t* spf_ir_routine_suchen(SPF_ir_modul_t* modul, BIS_text_t name);

SPF_ir_global_t* spf_ir_global_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    BIS_text_t name,
    SPF_ir_typ_e typ,
    g64 byte_größe,
    g64 ausrichtung);

SPF_ir_global_t* spf_ir_global_suchen(SPF_ir_modul_t* modul, BIS_text_t name);

SPF_ir_vtable_t* spf_ir_vtable_hinzufügen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t name);
SPF_ir_vtable_t* spf_ir_vtable_suchen(SPF_ir_modul_t* modul, BIS_text_t name);

// Name einer Routine ohne den Pfad ihres Moduls davor
BIS_text_t spf_ir_kurzname(BIS_text_t name);

// Rufstelle `innen`, nachdem ihre Routine an der Rufstelle `außen` eingebettet wurde
g32 spf_ir_rufstelle_einbetten(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 innen, g32 außen);
// Merkt an jeder Anweisung, aus welcher Routine sie stammt. Nach dem Senken, vor der Optimierung
void spf_ir_profil_vorbereiten(BIS_speicher_t* speicher, SPF_ir_modul_t* modul);

g32 spf_ir_text_internieren(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t text);
g32 spf_ir_daten_internieren(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t daten);

// Nummer eines Quelltexts für SPF_ir_ort_t.quelle; legt ihn beim ersten Mal an
g32 spf_ir_quelle_eintragen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t name, BIS_text_t inhalt);
// Zeile und Spalte (1-basiert); beide 0 ohne Quellstelle. Nicht aus mehreren Fäden zugleich
SPF_ir_quelle_t* spf_ir_ort_auflösen(SPF_ir_modul_t* modul, SPF_ir_ort_t ort, g32* zeile, g32* spalte);

SPF_ir_block_t* spf_ir_block_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    BIS_text_t name);

void spf_ir_block_verbinden(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    g32 von_block_id,
    g32 nach_block_id);

g32 spf_ir_wert_neu(BIS_speicher_t* speicher, SPF_ir_routine_t* routine, SPF_ir_typ_e typ);
g32 spf_ir_block_parameter_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    g32 block_id,
    SPF_ir_typ_e typ);
void spf_ir_cfg_neu_aufbauen(BIS_speicher_t* speicher, SPF_ir_routine_t* routine);

SPF_ir_anweisung_t* spf_ir_anweisung_anfügen(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    g32 block_id,
    SPF_ir_anweisung_t anweisung);

w32 spf_ir_modul_prüfen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_diagnostik_t* diagnostik);

// Dasselbe nur für die Routinen ab Nummer `ab`
w32 spf_ir_routinen_prüfen(
    BIS_speicher_t* speicher, SPF_ir_modul_t* modul, n64 ab, SPF_diagnostik_t* diagnostik);

// Erste fremde Routine, die von `start_id` (oder der Initialisierung) statisch erreichbar ist, sonst NULL.
// Der Standard-Speicherwirt zählt mit, sobald erreichbarer Code umgebung/speicherwirt liest.
// Erste von `start_id` erreichbare Routine, die eine Werkbank benutzt, sonst NULL
// Die erste erreichbare Routine, die eine Werkbank ruft; mit `auch_knoten` auch eine, die nur Syntaxknoten liest
SPF_ir_routine_t* spf_ir_werkbank_erreichbar(
    BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id, w32 auch_knoten);
SPF_ir_routine_t* spf_ir_fremd_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id);
// Ohne den Standard-Speicherwirt: für Fehler vor dem Lauf. Ob er wirklich anfordert, zeigt erst der Lauf.
SPF_ir_routine_t* spf_ir_fremd_ausdrücklich_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id);
// Je Routine, ob sie zur Laufzeit von `start_id`, der Initialisierung oder einem Export erreichbar ist
n8* spf_ir_laufzeit_routinen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id);
// Erste ausdrücklich erreichbare fremde Routine, für die `vorhanden` unwahr liefert (Bibliothek NULL:
// Aufruf über einen C-Funktionszeiger)
typedef w32 (*SPF_ir_vorhanden_fn)(const struct SPF_ir_bibliothek_t* bibliothek, BIS_text_t symbol);
SPF_ir_routine_t* spf_ir_fremd_fehlend(
    BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id, SPF_ir_vorhanden_fn vorhanden);
// Ob von dort der Start eines Fadens oder, wo es Fäden gibt, einer Faser statisch erreichbar ist
w32 spf_ir_fäden_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id);

void spf_ir_modul_ausgeben(SPF_ir_modul_t* modul, FILE* ausgabe);

#endif
