#ifndef __SPF_BACKEND_H__
#define __SPF_BACKEND_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"

#include <stdio.h>

typedef struct SPF_backend_optionen_t SPF_backend_optionen_t;
typedef struct SPF_backend_ergebnis_t SPF_backend_ergebnis_t;
typedef struct SPF_backend_t          SPF_backend_t;

typedef BIS_SegmentFeld(char) SPF_ausgabe_puffer_t;

// Rufe von SSS in den Ersteller (k/workbench.md); die Reihenfolge entspricht SYN_EINGEBAUT_WERKBANK_*
// So viele Argumente hat ein Ruf höchstens (SetzeProgrammparameter: Kennung und drei Texte)
#define SPF_WERKBANK_MAX_ARGUMENTE 4

typedef enum SPF_werkbank_ruf_e
{
    SPF_WERKBANK_NEU = 0,         // (name) -> Kennung
    SPF_WERKBANK_ZERSTÖREN,       // (kennung)
    SPF_WERKBANK_DATEI,           // (kennung; pfad)
    SPF_WERKBANK_QUELLTEXT,       // (kennung; name; inhalt)
    SPF_WERKBANK_SPEISE_EIN,      // (kennung; name; quelltext)
    SPF_WERKBANK_TEXT,            // (kennung; feld; text): Einstellung setzen
    SPF_WERKBANK_ZAHL,            // (kennung; feld; zahl): Einstellung setzen
    SPF_WERKBANK_BAUEN,           // (kennung; fülle; platz) -> Bool
    SPF_WERKBANK_EREIGNIS_ZAHL,   // (kennung; feld) -> G64: aus dem laufenden Ereignis
    SPF_WERKBANK_EREIGNIS_TEXT,   // (kennung; feld) -> Text
    SPF_WERKBANK_EREIGNIS_SYMBOL, // (kennung) -> *Selbst/Symbol
    SPF_WERKBANK_DEKLARATIONEN,   // (kennung) -> []*Selbst/Symbol
    SPF_WERKBANK_MODULE,          // (kennung) -> []*Selbst/Symbol
    SPF_WERKBANK_WURZELKNOTEN,    // (kennung; datei) -> Knotenkennung (0 = nicht gefunden)
    SPF_WERKBANK_KNOTEN_TEXT,     // (knoten; feld) -> Text (Quelltext/Name/Datei)
    SPF_WERKBANK_KNOTEN_ZAHL,     // (knoten; feld) -> G64 (Art/Eltern/Spanne/HatTyp/HatBezug)
    SPF_WERKBANK_KNOTEN_KINDER,   // (knoten) -> []Knotenkennung
    SPF_WERKBANK_KNOTEN_SYMBOL,   // (knoten; feld) -> *Selbst/Symbol (Typ/Bezug)
    SPF_WERKBANK_KNOTEN_ÄNDERN,   // (knoten; aktion; text) -> Bool
    SPF_WERKBANK_KNOTEN_VERSCHIEBE, // (knoten; ziel) -> Bool
    SPF_WERKBANK_PROGRAMMPARAMETER, // (kennung; datei; name; quelltext)
    SPF_WERKBANK_CODE_KNOTEN,     // (code) -> Knotenkennung: erledigt die VM selbst (spf/vm_code.c)
    SPF_WERKBANK_KNOTEN_CODE,     // (knoten) -> Code
    SPF_WERKBANK_SYMBOL_RUMPF,    // (*Selbst/Symbol) -> Knotenkennung (0 = kein Rumpf); eigene Symbole kennt die VM
    SPF_WERKBANK_ABONNIERE,       // (kennung; routine; zustand)
    // Kein Ruf in die Werkbank, die VM erledigt ihn selbst; so viele Argumente wie nötig (spf/vm_code.c)
    SPF_WERKBANK_CODE_BAUEN,
} SPF_werkbank_ruf_e;

#define SPF_MELDUNG_SYMBOL_UNBEKANNT \
    "»Rumpf« braucht ein Symbol aus »Info« oder einer Werkbank, die es noch gibt, und keine Kopie davon"

// Rufe an einem Syntaxknoten. Er gehört einer Werkbank oder zu einem Wert vom Typ `Code`; dann antwortet die VM
static inline w32
spf_werkbank_ruf_ist_knoten(g64 ruf)
{
    return (ruf >= SPF_WERKBANK_KNOTEN_TEXT && ruf <= SPF_WERKBANK_KNOTEN_VERSCHIEBE) || ruf == SPF_WERKBANK_KNOTEN_CODE;
}

// Felder für »WerkbankKnotenZahl« und »WerkbankKnotenText« (Nummern wie in std/ersteller.sss)
enum
{
    SPF_KNOTEN_ZAHL_ELTERN = 0,
    SPF_KNOTEN_ZAHL_ZEILE,
    SPF_KNOTEN_ZAHL_SPALTE,
    SPF_KNOTEN_ZAHL_END_ZEILE,
    SPF_KNOTEN_ZAHL_END_SPALTE,
    SPF_KNOTEN_ZAHL_ANFANG,
    SPF_KNOTEN_ZAHL_ENDE,
    SPF_KNOTEN_ZAHL_ART,
    SPF_KNOTEN_ZAHL_HAT_TYP,
    SPF_KNOTEN_ZAHL_HAT_BEZUG,
};

enum
{
    SPF_KNOTEN_TEXT_QUELLTEXT = 0,
    SPF_KNOTEN_TEXT_NAME,
    SPF_KNOTEN_TEXT_DATEI,
    SPF_KNOTEN_TEXT_ZEICHEN,
    SPF_KNOTEN_TEXT_ANZAHL,
};

// Was die laufende VM dem Dienst hinter einem Ruf anbietet; gilt nur während dieses Rufs
typedef struct SPF_vm_sicht_t SPF_vm_sicht_t;
struct SPF_vm_sicht_t
{
    void* vm;
    const struct SPF_selbst_schema_t* selbst_schema;
    BIS_text_t (*TextLesen)(SPF_vm_sicht_t* sicht, n64 wert);
    // Legt `text` für den Rest des Laufs ab; `unwahr`, wenn der Textbereich voll ist
    w32 (*TextAnlegen)(SPF_vm_sicht_t* sicht, BIS_text_t text, n64* wert);
    // Eigener Speicherbereich je Werkbank im VM-Speicher (lebt bis BereichFreigeben / Zerstöre)
    w32 (*BereichAnfordern)(SPF_vm_sicht_t* sicht, n64 eigentümer, n64 größe, n64 ausrichtung,
        n8** host_zgr, n64* vm_adr);
    void (*BereichFreigeben)(SPF_vm_sicht_t* sicht, n64 eigentümer);
    // Ruft den Routinenwert mit höchstens zwei Argumenten; `unwahr` mit Meldung bei einem Laufzeitfehler
    w32 (*Rufen)(SPF_vm_sicht_t* sicht, n64 routinenwert, const n64* argumente, g32 anzahl,
        n64* ergebnis, BIS_text_t* fehler);
};

typedef struct SPF_vm_dienst_t SPF_vm_dienst_t;
struct SPF_vm_dienst_t
{
    void* kontext;
    w32 (*Ausführen)(void* kontext, SPF_vm_sicht_t* sicht, g32 ruf, const n64* argumente, g32 anzahl,
        n64* ergebnis, BIS_text_t* fehler);
};

// Wer einem Lauf der VM zusieht (spf/inspektor.c). Die Rufe kommen aus dem Faden, der gerade ausführt.
struct SPF_vm_ebene_t; // spf/vm.c: ein Eintritt in den Interpreter mit seinem Aufrufstapel
typedef struct SPF_vm_inspektion_t SPF_vm_inspektion_t;
struct SPF_vm_inspektion_t
{
    void* kontext;
    void (*Betreten)(void* kontext, struct SPF_vm_ebene_t* ebene);
    void (*Verlassen)(void* kontext, struct SPF_vm_ebene_t* ebene);
    // Vor jedem Befehl; kehrt erst zurück, wenn es weitergehen soll. `unwahr` bricht den Lauf ab
    w32 (*VorBefehl)(void* kontext, struct SPF_vm_ebene_t* ebene);
    // Ein Laufzeitfehler, solange der Aufrufstapel noch steht
    void (*Fehler)(void* kontext, struct SPF_vm_ebene_t* ebene, BIS_text_t text);
    // Setzt die VM am Ende des Laufs: Ein aufgegebener Faden ruft hier noch an. Diese Struktur und der Kontext
    // müssen dann für immer bestehen bleiben
    w32 aufgegeben;
    // Sieht nur einem Aufruf aus `spf_vm_ebene_rufen` zu. Scheitert darin ein Callback aus C, endet nicht das
    // Programm: C bekommt null, und VorBefehl muss danach abbrechen
    w32 verschachtelt;
};

// Eine Routine im Profil eines Laufs. Eingebettete stehen unter ihrem eigenen Namen
typedef struct SPF_profil_eintrag_t
{
    g32 nummer;       // Routine in der IR
    BIS_text_t name;  // wie in der IR
    BIS_text_t datei; // leer ohne Quellstelle
    g32 zeile;
    w32 ist_fremd;
    n64 eigen_ns;     // in ihr selbst
    n64 gesamt_ns;    // auch in allem, was sie ruft
    n64 proben;       // so oft stand sie dabei zuoberst
} SPF_profil_eintrag_t;

// Ausführungszeit je Routine, durch Abtasten gemessen (spf/vm_profil.c); längste Eigenzeit zuerst
typedef struct SPF_profil_t
{
    SPF_profil_eintrag_t* einträge;
    g32 anzahl;
    n64 gemessen_ns; // über alle Fäden
    n64 proben;
} SPF_profil_t;

// Für `max_schritte`: keine Grenze (gewöhnlicher Programmlauf)
#define SPF_VM_OHNE_SCHRITTGRENZE UINT64_MAX

struct SPF_backend_optionen_t
{
    n64 max_schritte; // 0: Standardgrenze der VM
    n64 speicher_größe; // für lokale Variablen des Hauptfadens; 0: so viel wie nativ
    FILE* ausgabe;
    SPF_ausgabe_puffer_t* ausgabe_puffer;
    FILE* warnung_ausgabe; // NULL: stderr
    // > 0: Die Startroutine liefert eine Adresse; so viele Bytes dort ins Ergebnis kopieren (nur VM)
    n64 ergebnis_bytes;
    // NULL (Standard): fremder Code wird nie ausgeführt. Sonst erlaubt (nur VM, k/ffi.md 5.2)
    struct SPF_fremd_t* fremd;
    // NULL (Standard): keine Werkbank. Sonst nimmt dieser Dienst ihre Rufe entgegen (nur VM)
    SPF_vm_dienst_t* werkbank;
    // Fäden (nur VM) brauchen dieselbe Erlaubnis wie fremder Code: `fremd` != NULL
    w32 fäden_verboten; // trotz Erlaubnis nie, z. B. in `#!`
    w32 beende_prozess; // Fehler in einem Lauf mit Fäden beendet den Prozess (Kommandozeile)
    // Programmargumente wie in /proc/self/cmdline: jedes mit Nullbyte; leer: die des Betriebssystems
    BIS_text_t argumente;
    // Ein fremder Aufruf darf den Lauf anhalten (nur WebAssembly); sonst ist das ein Laufzeitfehler
    w32 anhaltbar;
    // Die VM übersetzt häufig ausgeführte Routinen in Maschinencode (x86-64); die Ergebnisse sind dieselben
    w32 ohne_jit;
    w32 datenrennen; // in einem Lauf mit Fäden Datenrennen suchen und nach `warnung_ausgabe` melden; viel langsamer
    g32 jit_schwelle; // so oft wird eine Routine betreten, bevor sie übersetzt wird; 0: Standard
    w32 jit_ohne_sse42; // der JIT rechnet Bündel über C-Aufrufe wie auf einem Prozessor ohne SSE4.2 (für Prüfungen)
    struct SPF_vm_jit_t* jit; // setzt die VM selbst
    // NULL (Standard): niemand sieht zu. Sonst interpretiert die VM alles
    SPF_vm_inspektion_t* inspektion;
    struct SPF_vm_ebene_t* ebene; // setzt die VM selbst: der Eintritt, aus dem ein Callback kommt
    // NULL (Standard): nicht messen. Sonst kommt hierher, wo der Lauf seine Zeit verbringt; das Modul muss
    // `spf_ir_profil_vorbereiten` hinter sich haben. Braucht Fäden, nicht zusammen mit `inspektion`
    SPF_profil_t* profil;
    struct SPF_vm_profil_faden_t* profil_faden; // setzt die VM selbst: Lauf ohne Fäden
    // Für `code/Knoten()` und `Rumpf(symbol)`: Code liest sich mit den Erweiterungen, die in `code_schöpfer` an dieser
    // Stelle gelten; dort steht, was den Lauf auslöst. NULL (Standard): ohne Erweiterungen
    const struct SPF_schöpfer_t* code_schöpfer;
    SPF_stelle_t code_stelle;
};

// Stand eines angehaltenen Laufs; `spf_vm_fortsetzen` macht damit weiter
typedef struct SPF_vm_halt_t SPF_vm_halt_t;

// Quellstelle einer Anweisung; ohne Quellstelle ist `zeile` 0
typedef struct SPF_backend_stelle_t
{
    BIS_text_t datei;
    g32 zeile;
    g32 spalte;
} SPF_backend_stelle_t;

// So viele Aufrufer nennt ein Laufzeitfehler höchstens
#define SPF_BACKEND_AUFRUFER 6

struct SPF_backend_ergebnis_t
{
    w32 erfolgreich;
    SPF_vm_halt_t* halt; // != NULL: der Lauf wartet, alles andere hier gilt noch nicht
    SPF_ir_typ_e rückgabe_typ;
    g64 rückgabe_ganz;
    g64 rückgabe_hoch; // obere 64 Bit bei G128/N128
    d64 rückgabe_dezimal;
    n64 schritte_ausgeführt;
    BIS_text_t fehler_text;
    SPF_backend_stelle_t fehler_stelle; // wo das Programm stand (nur VM)
    SPF_backend_stelle_t fehler_aufrufer[SPF_BACKEND_AUFRUFER]; // von dort gerufen, der nächste zuerst; Zeile 0: keiner mehr
    w32 panik_gesteuert; // umgebung/panik_steuerung hat schon gemeldet: fehler_text nicht ausgeben
    n8* ergebnis_speicher; // Kopie von `ergebnis_bytes` Bytes
    // Mit `ergebnis_bytes`: der Speicher des Laufs, um den Bytes der Texte im Ergebnis zu folgen
    n8* vm_speicher;
    n64 vm_speicher_größe; // 0: ohne Grenze (fremder Code war erlaubt)
    n64 datenrennen; // so viele verschiedene Datenrennen hat der Lauf gemeldet
    w32 datenrennen_unvollständig; // der Speicher reichte nicht, um bis zum Ende zu prüfen
    w32 datenrennen_geteilt; // so viele Fäden und Fasern lebten zugleich, dass die Prüfung manche für eine hielt
    n64 jit_routinen; // so viele Routinen hat der Lauf in Maschinencode übersetzt
};

struct SPF_backend_t
{
    BIS_text_t name;
    void* (*Übersetzen)(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik);
    SPF_backend_ergebnis_t (*Ausführen)(
        BIS_speicher_t* speicher,
        void* artefakt,
        BIS_text_t start_routine,
        SPF_backend_optionen_t optionen);
};

#endif
