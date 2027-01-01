// JIT der VM für x86-64, eingebunden von vm.c.
//
// Häufig ausgeführte Routinen werden je Lauf aus dem Bytecode in Maschinencode übersetzt. Beide Welten teilen
// sich denselben Stand: Registerstapel, Rahmenstapel, Speicher und Schrittzähler. Der Maschinencode kann darum
// vor jedem Befehl aufhören (»Ausstieg«), und der Interpreter macht an genau dieser Stelle weiter. So bleiben
// seltene Befehle und alle Fehlerfälle allein Sache des Interpreters: Meldungen, Paniken und Schrittzahlen
// sind mit und ohne JIT dieselben.
//
// Aufrufe zwischen übersetzten Routinen legen nur einen VM-Rahmen an und springen; auf dem C-Stapel liegt nie
// mehr als ein Eintritt. Callbacks und Fäden brauchen deshalb nichts Besonderes.
//
// Registerbelegung im Maschinencode:
//   R15 Zustand (SPF_vm_jit_zustand_t)   R14 Register des laufenden Rahmens
//   R13 VM-Speicher + 1                  R12 restliche Schritte
//   RAX, RCX, RDX, XMM0, XMM1            Zwischenwerte innerhalb eines Befehls
//   alle übrigen                         Werte der Routine (Linear Scan über die Lebenszeiten)
//
// Ein Wert mit eigenem Register steht im VM-Register erst, wenn es jemand braucht: Lebt er über einen Befehl
// hinweg, der den Maschinencode verlässt, wird er schon beim Entstehen gespeichert (`durchschreiben`), sonst
// speichert ihn der Ausstieg.
//
// Bündel liegen wie Kommazahlen in XMM-Registern, aber mit allen 16 Byte; ihre Befehle wählt spf/x64_vektor.c. Ohne
// SSE4.2 bleiben sie im VM-Register, und vm_jit_hilfe rechnet. Ein D32 steht im Register als double, in einer Bahn
// als float.

#if (defined(__x86_64__) || defined(_M_X64)) && !defined(__wasm__)
#define SPF_VM_JIT 1
#include <cpuid.h>
#else
#define SPF_VM_JIT 0
#endif

typedef enum SPF_vm_jit_grund_e
{
    SPF_VM_JIT_BEFEHL,   // der Interpreter führt den Befehl bei `pc` aus
    SPF_VM_JIT_AUFRUF,   // der oberste Rahmen gehört einer noch nicht übersetzten Routine
    SPF_VM_JIT_RÜCKKEHR, // zurück in einen Rahmen, den der Interpreter gerufen hat
} SPF_vm_jit_grund_e;

// Was Maschinencode und Interpreter austauschen; je Aufruf des Interpreters einer
typedef struct SPF_vm_jit_zustand_t
{
    SPF_vm_jit_t* jit;
    n64 rest; // Schritte
    SPF_vm_wert_t* regs;
    SPF_vm_wert_t* reg_stapel;
    SPF_vm_wert_t* reg_ende;
    SPF_vm_rahmen_t* rahmen;
    SPF_vm_rahmen_t* rahmen_anfang;
    SPF_vm_rahmen_t* rahmen_ende;
    n64 sp;
    n64 sp_grenze;
    n64 faser_abstand; // 0 minus die Adresse der lokalen Variablen dieser Faser; nur, wenn das Programm Fasern startet
    n64 faser_belegt; // so viele Bytes davon gibt es schon, 0 im Faden
    n64 min_adresse; // nur ohne Speichergrenze: Adressen darunter prüft der Interpreter
    const SPF_vm_bereiche_t* bereiche;
    const n64* profil_offen; // SPF_vm_profil_faden_t.offen_ns; NULL ohne Profil
    SPF_vm_wert_t rückgabe[16];
} SPF_vm_jit_zustand_t;

#if !SPF_VM_JIT

struct SPF_vm_jit_t
{
    w32 mit_fasern;
};

static void
vm_jit_init(SPF_vm_jit_t* jit, SPF_vm_programm_t* prog, n8* mem, n64 mem_größe, const SPF_backend_optionen_t* opt, w32 mit_fäden)
{
    (void)jit; (void)prog; (void)mem; (void)mem_größe; (void)opt; (void)mit_fäden;
}

static void
vm_jit_freigeben(SPF_vm_jit_t* jit)
{
    (void)jit;
}

static n64
vm_jit_anzahl(const SPF_vm_jit_t* jit)
{
    (void)jit;
    return 0;
}

static void*
vm_jit_eintritt(SPF_vm_jit_t* jit, const SPF_vm_rahmen_t* rahmen, w32* übersetzt)
{
    (void)jit; (void)rahmen; (void)übersetzt;
    return NULL;
}

static SPF_vm_jit_grund_e
vm_jit_laufen(SPF_vm_jit_t* jit, SPF_vm_jit_zustand_t* zustand, void* code)
{
    (void)jit; (void)zustand; (void)code;
    return SPF_VM_JIT_BEFEHL;
}

#else

#define JIT_CODE_BEREICH    (64LL * 1024 * 1024)
#define JIT_VORLAUF         200    // Sprünge und Aufrufe eines Laufs, bevor der JIT überhaupt etwas anlegt
#define JIT_SCHWELLE        40     // so oft wird eine Routine betreten oder in ihr gesprungen, bevor sie übersetzt wird
#define JIT_MAX_BEFEHLE     30000  // größere Routinen bleiben beim Interpreter
#define JIT_MAX_NULLEN      256    // bis hier ohne Schleife
#define JIT_MAX_KOPIEREN    128    // bis hier ohne Aufruf
#define JIT_AUSRICHTEN      512    // längere Schleifen bleiben, wo sie im Codespeicher gerade landen
#define JIT_MIN_STRECKE     4      // so viele Befehle bis zum nächsten Ausstieg lohnen einen Wiedereintritt

typedef struct SPF_vm_jit_code_t
{
    g32 parameter_ende; // bis zu diesem Befehl liest die Routine Parameter
    n32 eintritte[];    // je Befehl: Versatz im Codebereich oder 0
} SPF_vm_jit_code_t;

// Liest auch der Maschinencode: 32 Byte je Routine
typedef struct SPF_vm_jit_routine_t
{
    void* einstieg; // nie NULL: vor dem Übersetzen der Ausstieg SPF_VM_JIT_AUFRUF
    SPF_vm_jit_code_t* code;
    g32 code_start;
    g32 register_anzahl;
    g32 parameter_anzahl; // -1: fremd
    g32 wärme;            // < 0: wird nie übersetzt
} SPF_vm_jit_routine_t;

_Static_assert(sizeof(SPF_vm_jit_routine_t) == 32, "Der Maschinencode rechnet mit 32 Byte je Routine");
_Static_assert(sizeof(SPF_vm_wert_t) == 16, "Der Maschinencode rechnet mit 16 Byte je VM-Register");

typedef g32 (*vm_jit_betreten_fn)(SPF_vm_jit_zustand_t* zustand, void* code);

struct SPF_vm_jit_t
{
    SPF_vm_programm_t* prog;
    n8* mem;
    n64 mem_größe;
    w32 ohne_grenze;
    w32 mit_fasern; // setzt vm_lauf_erstellen
    w32 überlauf_prüfung;
    w32 mit_fäden;
    w32 mit_sse42; // Bündel in Registern
    w32 mit_profil; // der Maschinencode sieht nach, ob Zeit zu buchen ist
    g32 schwelle;
    g32 vorlauf;
    g32 stand; // 0: noch nichts angelegt, 1: bereit, -1: geht hier nicht
    BIS_sperre_t sperre;
    w32 hat_sperre;
    n8* code;
    g64 code_benutzt;
    SPF_vm_jit_routine_t* routinen;
    BIS_speicher_t dauer;  // Eintrittstabellen: bis zum Ende des Laufs
    BIS_speicher_t arbeit; // je Übersetzung
    vm_jit_betreten_fn betreten;
    g64 ausstieg_befehl; // Versätze im Codebereich
    g64 ausstieg_aufruf;
    g64 ausstieg_rückkehr;
    n64 anzahl;
};

// --- Übersetzen einer Routine --------------------------------------------------------------------

typedef enum JIT_ort_e
{
    JIT_ORT_KEINER, // nie gelesen
    JIT_ORT_SPEICHER,
    JIT_ORT_REG,
    JIT_ORT_XMM,
    JIT_ORT_KONSTANTE,
} JIT_ort_e;

typedef enum JIT_klasse_e
{
    JIT_KLASSE_GANZ,
    JIT_KLASSE_GLEIT,
    JIT_KLASSE_BÜNDEL, // alle 16 Byte eines XMM-Registers
    JIT_KLASSE_BREIT,  // 128 Bit, ohne SSE4.2 auch Bündel: immer im VM-Register
} JIT_klasse_e;

typedef enum JIT_art_e
{
    JIT_ART_NATIV,
    JIT_ART_AUFRUF,
    JIT_ART_HILFE,    // C-Routine führt den Befehl aus (vm_jit_hilfe)
    JIT_ART_AUSSTIEG, // Interpreter führt den Befehl aus
    JIT_ART_PARALLEL, // Kopien für Blockparameter: `länge` Paare
    JIT_ART_TEIL,     // gehört zum Befehl davor
} JIT_art_e;

typedef struct JIT_wert_t
{
    n8 klasse;
    n8 ort;
    w32 durchschreiben;
    w32 blockübergreifend;
    g32 reg;
    g32 start; // Punkte: 2 * Befehl liest, 2 * Befehl + 1 schreibt
    g32 ende;
    g32 schreibt;
    g32 liest;
    g32 block;  // des ersten Vorkommens
    g32 global; // Nummer in den Bitfeldern oder -1
    g32 partner; // möglichst dasselbe Register
    n64 nutzen;
    n64 konstante;
    n64 platz; // Zeiger in den eigenen Rahmen: so viele Bytes dahinter gehören sicher dazu
} JIT_wert_t;

typedef struct JIT_befehl_t
{
    n8 art;
    w32 block_anfang;
    w32 schleifen_kopf;
    w32 eintritt; // nach Aufruf oder Ausstieg geht es hier weiter
    g32 block;
    g32 tiefe;
    g32 länge; // nur PARALLEL
    g32 marke;
} JIT_befehl_t;

typedef struct JIT_block_t
{
    g32 anfang;
    g32 ende; // einschließlich
    g32 nach[2];
    g32 schleife; // Kopf der innersten Schleife, zu der er gehört, sonst -1
} JIT_block_t;

typedef struct JIT_ausstieg_t
{
    g32 marke;
    g32 pc;
    n32 zurück; // schon abgezogene, aber nicht ausgeführte Schritte
    g32 anzahl;
    g32* werte; // vorher noch zu speichern
} JIT_ausstieg_t;

typedef struct JIT_kopf_t
{
    g32 pc;
    g32 anzahl;
    g32* werte; // zu laden
} JIT_kopf_t;

typedef struct JIT_festdaten_t
{
    n64 unten;
    n64 oben;
    g32 marke;
} JIT_festdaten_t;

typedef struct JIT_t
{
    SPF_vm_jit_t* jit;
    BIS_speicher_t* speicher;
    SPF_vm_programm_t* prog;
    SPF_vm_routine_t* routine;
    SPF_ir_routine_t* ir;
    SPF_x64_kodierer_t kod;
    g64 basis; // Versatz dieses Codes im Codebereich
    g32 n;
    SPF_vm_befehl_t** bef;
    JIT_befehl_t* info;
    g32 wert_anzahl;
    g32 ir_werte;
    JIT_wert_t* werte;
    g32 block_anzahl;
    JIT_block_t* blöcke;
    g32* sortiert; // Werte mit Register oder Konstante, nach Anfang
    g32 sortiert_anzahl;
    n64* satz_liest;    // Bitfelder des Blocks, den jit_lebenszeiten gerade ansieht
    n64* satz_schreibt;
    g32* reihenfolge; // der Blöcke im Maschinencode
    // Während der Ausgabe
    g32 danach; // erster Befehl des Blocks, der im Maschinencode folgt, sonst `n`
    g32 nächster;
    g32* aktiv;
    g32 aktiv_anzahl;
    g32 pc;
    g32 strecke_ende; // erster Befehl, der nicht mehr zur laufenden Zählstrecke gehört
    JIT_ausstieg_t* letzter_ausstieg;
    g32 rückkehr_marke; // Rückgabe an den Interpreter; -1: kommt nicht vor
    BIS_SegmentFeld(JIT_ausstieg_t) ausstiege;
    BIS_SegmentFeld(JIT_kopf_t) köpfe;
    BIS_SegmentFeld(JIT_festdaten_t) festdaten; // stehen hinter dem Code
    g32* eintritt_marken;
} JIT_t;

#define JIT_Z   SPF_X64_R15
#define JIT_R   SPF_X64_R14
#define JIT_MEM SPF_X64_R13
#define JIT_N   SPF_X64_R12
#define JIT_A   SPF_X64_RAX
#define JIT_C   SPF_X64_RCX
#define JIT_D   SPF_X64_RDX
#define JIT_X0  SPF_X64_XMM0
#define JIT_X1  SPF_X64_XMM1

#define JIT_Z_FELD(F) ((g32)offsetof(SPF_vm_jit_zustand_t, F))
#define JIT_RA_FELD(F) ((g32)offsetof(SPF_vm_rahmen_t, F))
#define JIT_RAHMEN ((g32)sizeof(SPF_vm_rahmen_t))

static const g32 JIT_REGISTER[] = {
    SPF_X64_RBX, SPF_X64_RBP, SPF_X64_RSI, SPF_X64_RDI, SPF_X64_R8, SPF_X64_R9, SPF_X64_R10, SPF_X64_R11,
};
#define JIT_REGISTER_ANZAHL 8
#define JIT_XMM_ERSTES      2
#define JIT_XMM_ANZAHL      14

static void*
jit_anfordern(JIT_t* j, n64 größe)
{
    void* erg = j->speicher->Anfordern(j->speicher, (g64)(größe > 0 ? größe : 1));
    memset(erg, 0, (size_t)(größe > 0 ? größe : 1));
    return erg;
}

static w32
jit_passt_32(g64 wert)
{
    return wert >= INT32_MIN && wert <= INT32_MAX;
}

static JIT_wert_t*
jit_wert(JIT_t* j, g32 v)
{
    return v >= 0 && v < j->wert_anzahl ? &j->werte[v] : NULL;
}

static g32
jit_argument(const JIT_t* j, const SPF_vm_befehl_t* b, g32 k)
{
    return bis_sf_wert(&j->prog->aufruf_argumente, (n64)(b->arg_start + k));
}

static w32
jit_ist_vergleich(SPF_ir_op_e op)
{
    return op >= SPF_IR_OP_GLEICH && op <= SPF_IR_OP_GRÖSSER_GLEICH;
}

// Wert, den der Befehl schreibt, oder -1
static g32
jit_ziel(const SPF_vm_befehl_t* b)
{
    switch (b->op)
    {
        case SPF_IR_OP_SPEICHERN:
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_NULLEN:
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_ATOMAR_SPEICHERN:
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
        case SPF_IR_OP_AUSGABE:
        case SPF_IR_OP_PROTOKOLL_ZEILE:
        case SPF_IR_OP_LECK_MELDEN:
        case SPF_IR_OP_FADEN_WARTEN:
        case SPF_IR_OP_FADEN_LOSLÖSEN:
        case SPF_IR_OP_FASER_NACHGEBEN:
        case SPF_IR_OP_ADRESSE_WECKEN:
        case SPF_IR_OP_PANIK:
        case SPF_IR_OP_SPRUNG:
        case SPF_IR_OP_VERZWEIGUNG:
        case SPF_IR_OP_RÜCKGABE:
            return -1;
        default:
            return b->ziel;
    }
}

// Ruft `besuchen` für jeden Wert, den der Befehl liest. Unbekannte Befehle melden lieber zu viel.
typedef void (*jit_besuch_fn)(JIT_t* j, g32 p, g32 v);

static void
jit_gelesene(JIT_t* j, g32 p, jit_besuch_fn besuchen)
{
    const SPF_vm_befehl_t* b = j->bef[p];
    w32 a = true;
    w32 zwei = true;
    w32 argumente = false;
    switch (b->op)
    {
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_DEZIMAL:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_NICHTS:
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_VTABLE_ADRESSE:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_RÜCKRUF_ADRESSE:
        case SPF_IR_OP_ERGEBNIS:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
        case SPF_IR_OP_FASER_NACHGEBEN:
        case SPF_IR_OP_SPRUNG:
            a = false;
            zwei = false;
            break;
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_NULLEN:
        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        case SPF_IR_OP_VERZWEIGUNG:
        case SPF_IR_OP_PANIK:
        case SPF_IR_OP_BÜNDEL_ALLE:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
            zwei = false;
            break;
        case SPF_IR_OP_AUFRUF:
            a = j->info[p].art == JIT_ART_AUSSTIEG; // C-Funktionszeiger
            zwei = false;
            argumente = true;
            break;
        case SPF_IR_OP_AUFRUF_INDIREKT:
            zwei = false;
            argumente = true;
            break;
        case SPF_IR_OP_RÜCKGABE:
            a = b->arg_anzahl <= 0;
            zwei = false;
            argumente = true;
            break;
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
        case SPF_IR_OP_FADEN_STARTEN:
        case SPF_IR_OP_FASER_STARTEN:
        case SPF_IR_OP_ADRESSE_WARTEN:
        case SPF_IR_OP_WERKBANK:
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            argumente = true;
            break;
        default:
            break;
    }
    if (a) besuchen(j, p, b->a);
    if (zwei) besuchen(j, p, b->b);
    if (argumente)
    {
        g32 anzahl = b->arg_anzahl;
        if (anzahl == 0 && b->op != SPF_IR_OP_AUFRUF && b->op != SPF_IR_OP_AUFRUF_INDIREKT &&
            b->op != SPF_IR_OP_RÜCKGABE && b->op != SPF_IR_OP_WERKBANK)
        {
            anzahl = 1; // diese Befehle lesen Argument 0, ohne die Anzahl anzusehen
        }
        for (g32 k = 0; k < anzahl; ++k)
        {
            besuchen(j, p, jit_argument(j, b, k));
        }
    }
}

// Blockkopien lesen `länge` Quellen und schreiben ebenso viele Blockparameter
static void
jit_gelesene_alle(JIT_t* j, g32 p, jit_besuch_fn besuchen)
{
    if (j->info[p].art != JIT_ART_PARALLEL)
    {
        jit_gelesene(j, p, besuchen);
        return;
    }
    for (g32 k = 0; k < j->info[p].länge; ++k)
    {
        besuchen(j, p, j->bef[p + k]->a);
    }
}

static void
jit_geschriebene_alle(JIT_t* j, g32 p, jit_besuch_fn besuchen)
{
    if (j->info[p].art != JIT_ART_PARALLEL)
    {
        besuchen(j, p, jit_ziel(j->bef[p]));
        return;
    }
    for (g32 k = 0; k < j->info[p].länge; ++k)
    {
        besuchen(j, p, j->bef[p + j->info[p].länge + k]->ziel);
    }
}

// 16 Byte breit: 128-Bit-Zahl oder Bündel
static w32
jit_ist_breit(SPF_ir_typ_e typ)
{
    return typ >= SPF_IR_TYP_G128;
}

static w32
jit_ist_ganz_64(SPF_ir_typ_e typ)
{
    return !jit_ist_breit(typ) && !spf_ir_typ_ist_dezimal(typ);
}

// Rechnet der Maschinencode damit nicht selbst?
static w32
jit_braucht_hilfe(const JIT_t* j, SPF_ir_typ_e typ)
{
    return jit_ist_breit(typ) && !(j->jit->mit_sse42 && spf_ir_typ_ist_bündel(typ));
}

// Typ, mit dem der Befehl rechnet: Vergleiche tragen den ihrer Operanden in imm_ganz
static SPF_ir_typ_e
jit_rechentyp(const SPF_vm_befehl_t* b)
{
    return jit_ist_vergleich(b->op) ? (SPF_ir_typ_e)b->imm_ganz : b->typ;
}

static JIT_art_e
jit_art(JIT_t* j, const SPF_vm_befehl_t* b, w32 parameter_erlaubt)
{
    SPF_ir_typ_e typ = jit_rechentyp(b);
    w32 breit = jit_braucht_hilfe(j, typ);
    switch (b->op)
    {
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_DEZIMAL:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_NICHTS:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
        case SPF_IR_OP_SPRUNG:
        case SPF_IR_OP_VERZWEIGUNG:
        case SPF_IR_OP_RÜCKGABE:
        case SPF_IR_OP_NICHT:
            return JIT_ART_NATIV;

        case SPF_IR_OP_ALLOKA:
            return b->imm_ganz < 0x40000000 ? JIT_ART_NATIV : JIT_ART_AUSSTIEG;
        case SPF_IR_OP_ERGEBNIS:
            return b->imm_ganz >= 0 && b->imm_ganz < 16 ? JIT_ART_NATIV : JIT_ART_AUSSTIEG;
        case SPF_IR_OP_GLOBAL_ADRESSE:
            return b->imm_ganz >= 0 && (n64)b->imm_ganz < bis_sf_anzahl(&j->prog->global_versätze)
                ? JIT_ART_NATIV : JIT_ART_AUSSTIEG;
        case SPF_IR_OP_VTABLE_ADRESSE:
            return b->imm_ganz >= 0 && (n64)b->imm_ganz < bis_sf_anzahl(&j->prog->vtable_versätze)
                ? JIT_ART_NATIV : JIT_ART_AUSSTIEG;
        case SPF_IR_OP_PARAMETER:
            return parameter_erlaubt && b->imm_ganz >= 0 && b->imm_ganz < j->routine->parameter_anzahl
                ? JIT_ART_NATIV : JIT_ART_AUSSTIEG;

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            return breit ? JIT_ART_HILFE : JIT_ART_NATIV;
        case SPF_IR_OP_MOD:
            return breit ? JIT_ART_HILFE : spf_ir_typ_ist_dezimal(typ) ? JIT_ART_AUSSTIEG : JIT_ART_NATIV;
        case SPF_IR_OP_WANDELN:
            return breit || jit_braucht_hilfe(j, (SPF_ir_typ_e)b->imm_ganz) ? JIT_ART_HILFE : JIT_ART_NATIV;
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_SPEICHERN:
            // Text und Einheit kann vm_speicher_lesen nicht: der Interpreter meldet das
            return breit ? JIT_ART_HILFE
                : typ == SPF_IR_TYP_EINHEIT || typ == SPF_IR_TYP_TEXT ? JIT_ART_AUSSTIEG : JIT_ART_NATIV;

        case SPF_IR_OP_NULLEN:
            return b->imm_ganz <= JIT_MAX_NULLEN ? JIT_ART_NATIV : JIT_ART_HILFE;
        case SPF_IR_OP_KOPIEREN:
            return b->imm_ganz <= JIT_MAX_KOPIEREN ? JIT_ART_NATIV : JIT_ART_HILFE;
        case SPF_IR_OP_MATHE:
            return breit ? JIT_ART_HILFE
                : spf_ir_typ_ist_bündel(typ) || b->imm_ganz == SPF_MATHE_WURZEL || b->imm_ganz == SPF_MATHE_ABS
                ? JIT_ART_NATIV : JIT_ART_HILFE;
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_BÜNDEL_ALLE:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            return j->jit->mit_sse42 ? JIT_ART_NATIV : JIT_ART_HILFE;
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_TEXT_VERGLEICHEN:
            return JIT_ART_HILFE;

        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_ATOMAR_SPEICHERN:
        case SPF_IR_OP_ATOMAR_ADDIEREN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
        {
            g64 größe = spf_ir_typ_byte_größe(typ);
            return jit_ist_ganz_64(typ) && (größe == 4 || größe == 8) ? JIT_ART_NATIV : JIT_ART_AUSSTIEG;
        }

        case SPF_IR_OP_AUFRUF:
        {
            if (b->imm_ganz < 0 || (n64)b->imm_ganz >= bis_sf_anzahl(&j->prog->routinen))
            {
                return JIT_ART_AUSSTIEG;
            }
            const SPF_vm_routine_t* ziel = bis_sf_element(&j->prog->routinen, (n64)b->imm_ganz);
            return ziel->ist_fremd || ziel->parameter_anzahl != b->arg_anzahl ? JIT_ART_AUSSTIEG : JIT_ART_AUFRUF;
        }
        case SPF_IR_OP_AUFRUF_INDIREKT:
            return JIT_ART_AUFRUF;

        default:
            return JIT_ART_AUSSTIEG;
    }
}

// --- Aufbau: Blöcke, Lebenszeiten, Register ---

static void
jit_block_anfang(JIT_t* j, g64 pc)
{
    g64 p = pc - j->routine->code_start;
    if (p >= 0 && p < j->n)
    {
        j->info[p].block_anfang = true;
    }
}

static void
jit_zerlegen(JIT_t* j)
{
    j->info[0].block_anfang = true;
    w32 erster_ist_ziel = false;
    for (g32 p = 0; p < j->n; ++p)
    {
        const SPF_vm_befehl_t* b = j->bef[p];
        if (b->op == SPF_IR_OP_SPRUNG)
        {
            jit_block_anfang(j, b->a);
            erster_ist_ziel = erster_ist_ziel || b->a == j->routine->code_start;
        }
        else if (b->op == SPF_IR_OP_VERZWEIGUNG)
        {
            jit_block_anfang(j, b->b);
            jit_block_anfang(j, b->imm_ganz);
            erster_ist_ziel = erster_ist_ziel || b->b == j->routine->code_start || b->imm_ganz == j->routine->code_start;
        }
        if (spf_ir_op_ist_terminator(b->op) && p + 1 < j->n)
        {
            j->info[p + 1].block_anfang = true;
        }
    }
    for (g32 p = 0; p < j->n; ++p)
    {
        j->block_anzahl += j->info[p].block_anfang ? 1 : 0;
    }
    j->blöcke = jit_anfordern(j, (n64)j->block_anzahl * sizeof(JIT_block_t));

    g32 block = -1;
    for (g32 p = 0; p < j->n; ++p)
    {
        if (j->info[p].block_anfang)
        {
            ++block;
            j->blöcke[block] = (JIT_block_t){ .anfang = p, .nach = { -1, -1 }, .schleife = -1 };
        }
        j->blöcke[block].ende = p;
        j->info[p].block = block;
        if (j->info[p].art != JIT_ART_TEIL)
        {
            j->info[p].art = (n8)jit_art(j, j->bef[p], block == 0 && !erster_ist_ziel);
        }

        // Blockkopien: erst alle Quellen in die Zwischenregister hinter den IR-Werten, dann von dort in die Ziele
        if (j->info[p].art == JIT_ART_NATIV && j->bef[p]->op == SPF_IR_OP_KOPIE && j->bef[p]->ziel == j->ir_werte)
        {
            g32 paare = 1;
            while (p + paare < j->n && j->bef[p + paare]->op == SPF_IR_OP_KOPIE &&
                   j->bef[p + paare]->ziel == j->ir_werte + paare)
            {
                ++paare;
            }
            w32 vollständig = p + 2 * paare <= j->n;
            for (g32 k = 0; k < paare && vollständig; ++k)
            {
                const SPF_vm_befehl_t* b = j->bef[p + paare + k];
                vollständig = b->op == SPF_IR_OP_KOPIE && b->a == j->ir_werte + k;
            }
            if (vollständig)
            {
                j->info[p].art = JIT_ART_PARALLEL;
                j->info[p].länge = paare;
                for (g32 k = 1; k < 2 * paare; ++k)
                {
                    j->info[p + k].art = JIT_ART_TEIL;
                }
            }
        }
    }

    // Kanten und Schleifentiefe: Ein Rücksprung umschließt alles zwischen Ziel und Sprung
    for (g32 i = 0; i < j->block_anzahl; ++i)
    {
        JIT_block_t* bl = &j->blöcke[i];
        const SPF_vm_befehl_t* b = j->bef[bl->ende];
        g64 ziele[2] = { -1, -1 };
        if (b->op == SPF_IR_OP_SPRUNG)
        {
            ziele[0] = b->a;
        }
        else if (b->op == SPF_IR_OP_VERZWEIGUNG)
        {
            ziele[0] = b->b;
            ziele[1] = b->imm_ganz;
        }
        else if (!spf_ir_op_ist_terminator(b->op) && i + 1 < j->block_anzahl)
        {
            bl->nach[0] = i + 1;
        }
        for (g32 k = 0; k < 2; ++k)
        {
            g64 p = ziele[k] - j->routine->code_start;
            if (ziele[k] < 0 || p < 0 || p >= j->n)
            {
                continue;
            }
            bl->nach[k] = j->info[p].block;
            if (p <= bl->ende)
            {
                j->info[p].schleifen_kopf = true;
                j->info[p].tiefe += 1;
                if (bl->ende + 1 < j->n)
                {
                    j->info[bl->ende + 1].tiefe -= 1;
                }
            }
        }
    }
    for (g32 p = 1; p < j->n; ++p)
    {
        j->info[p].tiefe += j->info[p - 1].tiefe;
    }

    // Wo es nach einem Aufruf oder Ausstieg weitergeht. Kurze Strecken zwischen zwei Ausstiegen übernimmt der
    // Interpreter: Hinein und wieder heraus kostet mehr, als sie wert sind.
    for (g32 p = 0; p + 1 < j->n; ++p)
    {
        if (spf_ir_op_ist_terminator(j->bef[p]->op))
        {
            continue;
        }
        if (j->info[p].art == JIT_ART_AUFRUF)
        {
            j->info[p + 1].eintritt = true;
        }
        else if (j->info[p].art == JIT_ART_AUSSTIEG)
        {
            w32 lohnt = true;
            for (g32 k = 1; k <= JIT_MIN_STRECKE && p + k < j->n && lohnt; ++k)
            {
                if (j->info[p + k].art == JIT_ART_AUSSTIEG)
                {
                    lohnt = false;
                }
                else if (spf_ir_op_ist_terminator(j->bef[p + k]->op))
                {
                    break;
                }
            }
            j->info[p + 1].eintritt = lohnt;
        }
    }
}

// Sucht die innersten Schleifen (`schleife` der Blöcke) und legt die Reihenfolge der Blöcke im Maschinencode fest:
// Jede dieser Schleifen steht am Stück, der Kopf vorn, der Rest nach dem Ablauf; Wege hinaus kommen erst dahinter.
// Alles andere bleibt in der Reihenfolge der Befehle. Lebenszeiten und Register folgen den Befehlen und merken von
// der Reihenfolge nichts
static void
jit_reihen(JIT_t* j)
{
    g32 n = j->block_anzahl;
    j->reihenfolge = jit_anfordern(j, (n64)n * sizeof(g32));

    // Tiefensuche: `ablauf` nennt ab `erster` die erreichbaren Blöcke, jeden vor allen, zu denen er nicht zurückspringt
    g32* stapel = jit_anfordern(j, (n64)n * sizeof(g32));
    g32* ablauf = jit_anfordern(j, (n64)n * sizeof(g32));
    g32* platz = jit_anfordern(j, (n64)n * sizeof(g32)); // Stelle in `ablauf`
    n8* gesehen = jit_anfordern(j, (n64)n);
    n8* kante = jit_anfordern(j, (n64)n); // Nachfolger, den die Suche als Nächstes ansieht
    g32 erster = n;
    g32 höhe = 0;
    stapel[höhe++] = 0;
    gesehen[0] = 1;
    while (höhe > 0)
    {
        g32 i = stapel[höhe - 1];
        if (kante[i] == 2)
        {
            ablauf[--erster] = i;
            platz[i] = erster;
            --höhe;
            continue;
        }
        g32 nach = j->blöcke[i].nach[kante[i]++];
        if (nach >= 0 && !gesehen[nach])
        {
            gesehen[nach] = 1;
            stapel[höhe++] = nach;
        }
    }

    // Vorgänger von Block `i`: vorher[ab[i]] bis vorher[ab[i + 1] - 1]
    g32* ab = jit_anfordern(j, ((n64)n + 2) * sizeof(g32));
    g32* vorher = jit_anfordern(j, 2 * (n64)n * sizeof(g32));
    n8* ist_kopf = jit_anfordern(j, (n64)n);
    for (g32 k = erster; k < n; ++k)
    {
        for (g32 z = 0; z < 2; ++z)
        {
            g32 nach = j->blöcke[ablauf[k]].nach[z];
            if (nach >= 0)
            {
                ab[nach + 2] += 1;
                ist_kopf[nach] |= platz[nach] <= k;
            }
        }
    }
    for (g32 i = 2; i < n + 2; ++i)
    {
        ab[i] += ab[i - 1];
    }
    for (g32 k = erster; k < n; ++k)
    {
        for (g32 z = 0; z < 2; ++z)
        {
            g32 nach = j->blöcke[ablauf[k]].nach[z];
            if (nach >= 0)
            {
                vorher[ab[nach + 1]++] = ablauf[k];
            }
        }
    }

    // Zu einer Schleife gehört, wovon ein Weg zum Rücksprung führt, ohne über den Kopf zu gehen. Liegt darin ein
    // anderer Kopf, ist sie nicht die innerste. Führt auch ein Sprung mitten hinein, bleibt sie, wie sie ist
    g32* zuletzt = jit_anfordern(j, (n64)n * sizeof(g32)); // Kopf + 1 der Schleife, die den Block zuletzt sah
    g32* umfang = jit_anfordern(j, (n64)n * sizeof(g32));  // beim Kopf: Blöcke der Schleife
    for (g32 k = erster; k < n; ++k)
    {
        g32 kopf = ablauf[k];
        if (!ist_kopf[kopf])
        {
            continue;
        }
        g32 anzahl = 0;
        stapel[anzahl++] = kopf;
        zuletzt[kopf] = kopf + 1;
        w32 innerste = true;
        for (g32 q = 0; q < anzahl && innerste; ++q)
        {
            g32 i = stapel[q];
            innerste = j->blöcke[i].schleife < 0 && (q == 0 || !ist_kopf[i]);
            for (g32 v = ab[i]; v < ab[i + 1]; ++v)
            {
                g32 von = vorher[v];
                if (platz[von] < k)
                {
                    innerste = innerste && q == 0; // nur der Kopf darf von außen erreichbar sein
                }
                else if (zuletzt[von] != kopf + 1)
                {
                    zuletzt[von] = kopf + 1;
                    stapel[anzahl++] = von;
                }
            }
        }
        for (g32 q = 0; q < anzahl && innerste; ++q)
        {
            j->blöcke[stapel[q]].schleife = kopf;
        }
        umfang[kopf] = anzahl;
    }

    n8* steht = jit_anfordern(j, (n64)n);
    g32 fertig = 0;
    for (g32 i = 0; i < n; ++i)
    {
        if (steht[i])
        {
            continue;
        }
        g32 kopf = j->blöcke[i].schleife;
        if (kopf < 0)
        {
            j->reihenfolge[fertig++] = i;
            continue;
        }
        j->reihenfolge[fertig++] = kopf;
        steht[kopf] = 1;
        for (g32 k = platz[kopf] + 1, offen = umfang[kopf] - 1; offen > 0; ++k)
        {
            if (j->blöcke[ablauf[k]].schleife == kopf)
            {
                j->reihenfolge[fertig++] = ablauf[k];
                steht[ablauf[k]] = 1;
                --offen;
            }
        }
    }
}

static void
jit_besuch_vorkommen(JIT_t* j, g32 p, g32 v, w32 schreibt)
{
    JIT_wert_t* w = jit_wert(j, v);
    if (w == NULL)
    {
        return;
    }
    g32 block = j->info[p].block;
    if (w->block < 0)
    {
        w->block = block;
        w->blockübergreifend = !schreibt; // gelesen, bevor hier geschrieben wurde
    }
    else if (w->block != block)
    {
        w->blockübergreifend = true;
    }
    g32 tiefe = j->info[p].tiefe < 6 ? j->info[p].tiefe : 6;
    n64 gewicht = 1ULL << (3 * (tiefe > 0 ? tiefe : 0));
    w->nutzen += schreibt ? gewicht : 2 * gewicht;
    w->schreibt += schreibt ? 1 : 0;
    w->liest += schreibt ? 0 : 1;
    g32 punkt = 2 * p + (schreibt ? 1 : 0);
    if (punkt < w->start) w->start = punkt;
    if (punkt > w->ende) w->ende = punkt;
}

static void
jit_besuch_liest(JIT_t* j, g32 p, g32 v)
{
    jit_besuch_vorkommen(j, p, v, false);
}

static void
jit_besuch_schreibt(JIT_t* j, g32 p, g32 v)
{
    jit_besuch_vorkommen(j, p, v, true);
}

static void
jit_besuch_satz_liest(JIT_t* j, g32 p, g32 v)
{
    (void)p;
    JIT_wert_t* w = jit_wert(j, v);
    if (w != NULL && w->global >= 0 && (j->satz_schreibt[w->global / 64] >> (w->global % 64) & 1) == 0)
    {
        j->satz_liest[w->global / 64] |= 1ULL << (w->global % 64);
    }
}

static void
jit_besuch_satz_schreibt(JIT_t* j, g32 p, g32 v)
{
    (void)p;
    JIT_wert_t* w = jit_wert(j, v);
    if (w != NULL && w->global >= 0)
    {
        j->satz_schreibt[w->global / 64] |= 1ULL << (w->global % 64);
    }
}

// Lebenszeiten als ein Bereich je Wert. Werte, die Blockgrenzen überqueren, kommen aus der üblichen
// Rückwärtsrechnung über die Blöcke; nur sie bekommen eine Nummer in den Bitfeldern.
static void
jit_lebenszeiten(JIT_t* j)
{
    for (g32 v = 0; v < j->wert_anzahl; ++v)
    {
        JIT_wert_t* w = &j->werte[v];
        w->start = INT32_MAX;
        w->ende = -1;
        w->block = -1;
        w->global = -1;
        w->partner = -1;
        SPF_ir_typ_e typ = (n64)v < bis_sf_anzahl(&j->ir->wert_typen)
            ? bis_sf_wert(&j->ir->wert_typen, (n64)v) : SPF_IR_TYP_G128;
        w->klasse = jit_braucht_hilfe(j, typ) ? JIT_KLASSE_BREIT
            : spf_ir_typ_ist_bündel(typ) ? JIT_KLASSE_BÜNDEL
            : spf_ir_typ_ist_dezimal(typ) ? JIT_KLASSE_GLEIT : JIT_KLASSE_GANZ;
    }
    for (g32 p = 0; p < j->n; ++p)
    {
        if (j->info[p].art == JIT_ART_TEIL)
        {
            continue;
        }
        jit_gelesene_alle(j, p, jit_besuch_liest);
        jit_geschriebene_alle(j, p, jit_besuch_schreibt);
        if (j->info[p].art == JIT_ART_PARALLEL)
        {
            for (g32 k = 0; k < j->info[p].länge; ++k)
            {
                JIT_wert_t* quelle = jit_wert(j, j->bef[p + k]->a);
                JIT_wert_t* ziel = jit_wert(j, j->bef[p + j->info[p].länge + k]->ziel);
                if (quelle != NULL && ziel != NULL)
                {
                    quelle->partner = j->bef[p + j->info[p].länge + k]->ziel;
                    ziel->partner = j->bef[p + k]->a;
                }
            }
        }
    }

    g32 global = 0;
    for (g32 v = 0; v < j->wert_anzahl; ++v)
    {
        if (j->werte[v].blockübergreifend)
        {
            j->werte[v].global = global++;
        }
    }
    if (global == 0)
    {
        return;
    }

    n64 wörter = ((n64)global + 63) / 64;
    n64 je_art = (n64)j->block_anzahl * wörter;
    n64* liest = jit_anfordern(j, je_art * 4 * sizeof(n64));
    n64* schreibt = liest + je_art;
    n64* hinein = schreibt + je_art;
    n64* hinaus = hinein + je_art;
    for (g32 i = 0; i < j->block_anzahl; ++i)
    {
        j->satz_liest = liest + (n64)i * wörter;
        j->satz_schreibt = schreibt + (n64)i * wörter;
        for (g32 p = j->blöcke[i].anfang; p <= j->blöcke[i].ende; ++p)
        {
            if (j->info[p].art != JIT_ART_TEIL)
            {
                jit_gelesene_alle(j, p, jit_besuch_satz_liest);
                jit_geschriebene_alle(j, p, jit_besuch_satz_schreibt);
            }
        }
    }
    for (w32 geändert = true; geändert;)
    {
        geändert = false;
        for (g32 i = j->block_anzahl - 1; i >= 0; --i)
        {
            n64* aus = hinaus + (n64)i * wörter;
            n64* ein = hinein + (n64)i * wörter;
            for (n64 k = 0; k < wörter; ++k)
            {
                n64 neu = 0;
                for (g32 z = 0; z < 2; ++z)
                {
                    g32 nach = j->blöcke[i].nach[z];
                    neu |= nach >= 0 ? hinein[(n64)nach * wörter + k] : 0;
                }
                aus[k] = neu;
                n64 rein = liest[(n64)i * wörter + k] | (neu & ~schreibt[(n64)i * wörter + k]);
                geändert = geändert || rein != ein[k];
                ein[k] = rein;
            }
        }
    }
    for (g32 v = 0; v < j->wert_anzahl; ++v)
    {
        JIT_wert_t* w = &j->werte[v];
        if (w->global < 0)
        {
            continue;
        }
        n64 wort = (n64)w->global / 64;
        n64 bit = 1ULL << (w->global % 64);
        for (g32 i = 0; i < j->block_anzahl; ++i)
        {
            if ((hinein[(n64)i * wörter + wort] & bit) != 0 && 2 * j->blöcke[i].anfang < w->start + 1)
            {
                w->start = 2 * j->blöcke[i].anfang - 1; // schon vor dem ersten Befehl des Blocks da
            }
            if ((hinein[(n64)i * wörter + wort] & bit) != 0 && 2 * j->blöcke[i].anfang > w->ende)
            {
                w->ende = 2 * j->blöcke[i].anfang;
            }
            if ((hinaus[(n64)i * wörter + wort] & bit) != 0)
            {
                if (2 * j->blöcke[i].ende + 1 > w->ende) w->ende = 2 * j->blöcke[i].ende + 1;
                if (2 * j->blöcke[i].ende + 1 < w->start) w->start = 2 * j->blöcke[i].ende + 1;
            }
        }
    }
}

// Werte, die schon beim Übersetzen feststehen (auch Adressen: Der VM-Speicher liegt je Lauf fest), und Zeiger
// in den eigenen Rahmen, hinter denen sicher genug Platz ist
static void
jit_konstanten(JIT_t* j)
{
    for (g32 p = 0; p < j->n; ++p)
    {
        const SPF_vm_befehl_t* b = j->bef[p];
        JIT_wert_t* w = j->info[p].art == JIT_ART_NATIV ? jit_wert(j, jit_ziel(b)) : NULL;
        if (w == NULL || w->schreibt != 1 || w->klasse != JIT_KLASSE_GANZ)
        {
            continue;
        }
        w32 fest = true;
        n64 wert = 0;
        switch (b->op)
        {
            case SPF_IR_OP_KONST_GANZ: wert = (n64)b->imm_ganz; break;
            case SPF_IR_OP_KONST_BOOL: wert = b->imm_ganz != 0 ? 1 : 0; break;
            case SPF_IR_OP_KONST_NICHTS: wert = 0; break;
            case SPF_IR_OP_KONST_TEXT: wert = vm_adresse(j->jit->mem, j->prog->text_verbunde + (n64)b->imm_ganz * 16); break;
            case SPF_IR_OP_ROUTINE_ADRESSE: wert = (n64)b->imm_ganz | SPF_VM_ROUTINENWERT; break;
            case SPF_IR_OP_GLOBAL_ADRESSE:
                wert = vm_adresse(j->jit->mem, bis_sf_wert(&j->prog->global_versätze, (n64)b->imm_ganz));
                break;
            case SPF_IR_OP_VTABLE_ADRESSE:
                wert = vm_adresse(j->jit->mem, bis_sf_wert(&j->prog->vtable_versätze, (n64)b->imm_ganz));
                break;
            case SPF_IR_OP_ADRESSE_VERSATZ:
            {
                const JIT_wert_t* quelle = jit_wert(j, b->a);
                fest = quelle != NULL && quelle->ort == JIT_ORT_KONSTANTE;
                wert = fest ? quelle->konstante + (n64)b->imm_ganz : 0;
                if (quelle != NULL && b->imm_ganz >= 0 && (n64)b->imm_ganz < quelle->platz)
                {
                    w->platz = quelle->platz - (n64)b->imm_ganz;
                }
            } break;
            case SPF_IR_OP_ALLOKA:
                w->platz = b->imm_ganz > 0 ? (n64)b->imm_ganz : 8;
                fest = false;
                break;
            default:
                fest = false;
                break;
        }
        if (fest)
        {
            w->ort = JIT_ORT_KONSTANTE;
            w->konstante = wert;
        }
    }
}

static int
jit_nach_anfang(const void* a, const void* b)
{
    const JIT_wert_t* wa = *(const JIT_wert_t* const*)a;
    const JIT_wert_t* wb = *(const JIT_wert_t* const*)b;
    if (wa->start != wb->start)
    {
        return wa->start < wb->start ? -1 : 1;
    }
    return wa < wb ? -1 : wa > wb ? 1 : 0;
}

// Verteilt die Register. Wer keines bekommt oder keines wert ist, bleibt im VM-Register.
static void
jit_register_verteilen(JIT_t* j)
{
    // Vorsummen: Anzahl und Gewicht der Befehle vor `p`, nach denen alle Register neu geladen werden
    g32* anzahl = jit_anfordern(j, ((n64)j->n + 1) * sizeof(g32));
    n64* gewicht = jit_anfordern(j, ((n64)j->n + 1) * sizeof(n64));
    for (g32 p = 0; p < j->n; ++p)
    {
        n8 art = j->info[p].art;
        w32 verlässt = art == JIT_ART_AUFRUF || art == JIT_ART_HILFE || art == JIT_ART_AUSSTIEG;
        g32 tiefe = j->info[p].tiefe < 6 ? j->info[p].tiefe : 6;
        anzahl[p + 1] = anzahl[p] + (verlässt ? 1 : 0);
        gewicht[p + 1] = gewicht[p] + (verlässt ? 1ULL << (3 * (tiefe > 0 ? tiefe : 0)) : 0);
    }

    JIT_wert_t** reihe = jit_anfordern(j, (n64)j->wert_anzahl * sizeof(JIT_wert_t*));
    g32 reihe_anzahl = 0;
    for (g32 v = 0; v < j->wert_anzahl; ++v)
    {
        JIT_wert_t* w = &j->werte[v];
        if (w->ende < 0)
        {
            continue;
        }
        // Befehle mit start < 2p und ende > 2p: der Wert lebt über sie hinweg
        g32 von = w->start / 2 + (w->start >= 0 ? 1 : 0);
        g32 bis = (w->ende - 1) / 2; // letzter Befehl mit 2p < ende
        w32 überquert = bis >= von && anzahl[bis + 1] > anzahl[von];
        n64 kosten = überquert ? gewicht[bis + 1] - gewicht[von] : 0;
        w->durchschreiben = überquert;
        if (w->ort == JIT_ORT_KONSTANTE)
        {
            reihe[reihe_anzahl++] = w;
        }
        else if (w->liest == 0)
        {
            w->ort = JIT_ORT_KEINER;
        }
        else
        {
            w->ort = JIT_ORT_SPEICHER;
            if (w->klasse != JIT_KLASSE_BREIT && w->nutzen > 2 * kosten)
            {
                w->nutzen -= 2 * kosten;
                reihe[reihe_anzahl++] = w;
            }
        }
    }
    qsort(reihe, (size_t)reihe_anzahl, sizeof(JIT_wert_t*), jit_nach_anfang);

    JIT_wert_t* belegt[2][16] = {{0}};
    for (g32 i = 0; i < reihe_anzahl; ++i)
    {
        JIT_wert_t* w = reihe[i];
        if (w->ort == JIT_ORT_KONSTANTE)
        {
            continue;
        }
        w32 gleit = w->klasse == JIT_KLASSE_GLEIT || w->klasse == JIT_KLASSE_BÜNDEL;
        g32 plätze = gleit ? JIT_XMM_ANZAHL : JIT_REGISTER_ANZAHL;
        JIT_wert_t** liste = belegt[gleit ? 1 : 0];
        const JIT_wert_t* partner = jit_wert(j, w->partner);
        g32 frei = -1;
        g32 schwächster = -1;
        d64 schwächste_dichte = (d64)w->nutzen / (d64)(w->ende - w->start + 1);
        for (g32 k = 0; k < plätze; ++k)
        {
            if (liste[k] != NULL && liste[k]->ende < w->start)
            {
                liste[k] = NULL;
            }
            if (liste[k] == NULL)
            {
                g32 reg = gleit ? JIT_XMM_ERSTES + k : JIT_REGISTER[k];
                w32 wunsch = partner != NULL && partner->reg == reg &&
                    (partner->ort == JIT_ORT_REG || partner->ort == JIT_ORT_XMM);
                if (frei < 0 || wunsch)
                {
                    frei = k;
                }
                continue;
            }
            d64 dichte = (d64)liste[k]->nutzen / (d64)(liste[k]->ende - liste[k]->start + 1);
            if (dichte < schwächste_dichte)
            {
                schwächste_dichte = dichte;
                schwächster = k;
            }
        }
        if (frei < 0)
        {
            if (schwächster < 0)
            {
                continue; // `w` selbst ist am wenigsten wert
            }
            liste[schwächster]->ort = JIT_ORT_SPEICHER;
            frei = schwächster;
        }
        liste[frei] = w;
        w->ort = gleit ? JIT_ORT_XMM : JIT_ORT_REG;
        w->reg = gleit ? JIT_XMM_ERSTES + frei : JIT_REGISTER[frei];
    }

    j->sortiert = jit_anfordern(j, (n64)reihe_anzahl * sizeof(g32));
    for (g32 i = 0; i < reihe_anzahl; ++i)
    {
        if (reihe[i]->ort != JIT_ORT_SPEICHER)
        {
            j->sortiert[j->sortiert_anzahl++] = (g32)(reihe[i] - j->werte);
        }
    }
    j->aktiv = jit_anfordern(j, ((n64)j->sortiert_anzahl + 1) * sizeof(g32));
}

// --- Ausgabe ---

static g32
jit_platz(g32 v)
{
    return v * 16;
}

static void
jit_konstante_laden(JIT_t* j, SPF_x64_reg_e reg, n64 wert)
{
    spf_x64_mov_ri64(&j->kod, reg, (g64)wert);
}

static void
jit_konstante_speichern(JIT_t* j, SPF_x64_reg_e basis, g32 disp, n64 wert, SPF_x64_reg_e zwischen)
{
    if (jit_passt_32((g64)wert))
    {
        spf_x64_mov_mi32(&j->kod, true, basis, disp, (g32)(g64)wert);
        return;
    }
    jit_konstante_laden(j, zwischen, wert);
    spf_x64_mov_mr64(&j->kod, basis, disp, zwischen);
}

// Register mit dem Wert: sein eigenes oder `zwischen`
static SPF_x64_reg_e
jit_holen(JIT_t* j, g32 v, SPF_x64_reg_e zwischen)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w != NULL && w->ort == JIT_ORT_REG)
    {
        return (SPF_x64_reg_e)w->reg;
    }
    if (w != NULL && w->ort == JIT_ORT_KONSTANTE)
    {
        jit_konstante_laden(j, zwischen, w->konstante);
    }
    else if (w != NULL && w->ort == JIT_ORT_XMM)
    {
        spf_x64_movq_rx(&j->kod, zwischen, (SPF_x64_xmm_e)w->reg);
    }
    else
    {
        spf_x64_mov_rm64(&j->kod, zwischen, JIT_R, jit_platz(v));
    }
    return zwischen;
}

static void
jit_holen_nach(JIT_t* j, g32 v, SPF_x64_reg_e reg)
{
    spf_x64_mov_rr(&j->kod, reg, jit_holen(j, v, reg));
}

// Nur für Kommazahlen; Bündel holt jit_bündel_platz
static SPF_x64_xmm_e
jit_holen_x(JIT_t* j, g32 v, SPF_x64_xmm_e zwischen)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w != NULL && w->ort == JIT_ORT_XMM)
    {
        return (SPF_x64_xmm_e)w->reg;
    }
    if (w != NULL && (w->ort == JIT_ORT_REG || w->ort == JIT_ORT_KONSTANTE))
    {
        spf_x64_movq_xr(&j->kod, zwischen, jit_holen(j, v, JIT_A));
    }
    else
    {
        spf_x64_movsd_xm(&j->kod, zwischen, JIT_R, jit_platz(v));
    }
    return zwischen;
}

// Wo ein Ergebnis entstehen darf, wenn der Befehl danach nicht mehr aussteigt
static SPF_x64_reg_e
jit_ziel_reg(JIT_t* j, g32 v, SPF_x64_reg_e sonst)
{
    const JIT_wert_t* w = jit_wert(j, v);
    return w != NULL && w->ort == JIT_ORT_REG ? (SPF_x64_reg_e)w->reg : sonst;
}

static SPF_x64_xmm_e
jit_ziel_x(JIT_t* j, g32 v, SPF_x64_xmm_e sonst)
{
    const JIT_wert_t* w = jit_wert(j, v);
    return w != NULL && w->ort == JIT_ORT_XMM ? (SPF_x64_xmm_e)w->reg : sonst;
}

static void
jit_fertig(JIT_t* j, g32 v, SPF_x64_reg_e reg)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w == NULL || w->ort == JIT_ORT_KEINER)
    {
        return;
    }
    if (w->ort == JIT_ORT_REG)
    {
        spf_x64_mov_rr(&j->kod, (SPF_x64_reg_e)w->reg, reg);
    }
    else if (w->ort == JIT_ORT_XMM)
    {
        spf_x64_movq_xr(&j->kod, (SPF_x64_xmm_e)w->reg, reg);
    }
    if (w->ort == JIT_ORT_SPEICHER || w->durchschreiben)
    {
        spf_x64_mov_mr64(&j->kod, JIT_R, jit_platz(v), reg);
    }
}

// Kommazahl oder Bündel aus einem XMM-Register in den Speicher
static void
jit_x_ablegen(JIT_t* j, const JIT_wert_t* w, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e x)
{
    if (w->klasse == JIT_KLASSE_BÜNDEL) spf_x64_movups_mx(&j->kod, basis, disp, x);
    else spf_x64_movsd_mx(&j->kod, basis, disp, x);
}

static void
jit_x_aufnehmen(JIT_t* j, const JIT_wert_t* w, SPF_x64_xmm_e x, SPF_x64_reg_e basis, g32 disp)
{
    if (w->klasse == JIT_KLASSE_BÜNDEL) spf_x64_movups_xm(&j->kod, x, basis, disp);
    else spf_x64_movsd_xm(&j->kod, x, basis, disp);
}

static void
jit_fertig_x(JIT_t* j, g32 v, SPF_x64_xmm_e x)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w == NULL || w->ort == JIT_ORT_KEINER)
    {
        return;
    }
    if (w->ort == JIT_ORT_XMM)
    {
        spf_x64_movaps_xx(&j->kod, (SPF_x64_xmm_e)w->reg, x);
    }
    else if (w->ort == JIT_ORT_REG)
    {
        spf_x64_movq_rx(&j->kod, (SPF_x64_reg_e)w->reg, x);
    }
    if (w->ort == JIT_ORT_SPEICHER || w->durchschreiben)
    {
        jit_x_ablegen(j, w, JIT_R, jit_platz(v), x);
    }
}

static w32
jit_konstante(JIT_t* j, g32 v, n64* wert)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w == NULL || w->ort != JIT_ORT_KONSTANTE)
    {
        return false;
    }
    *wert = w->konstante;
    return true;
}

static void
jit_in_register(JIT_t* j, g32 v)
{
    const JIT_wert_t* w = &j->werte[v];
    if (w->ort == JIT_ORT_REG)
    {
        spf_x64_mov_rm64(&j->kod, (SPF_x64_reg_e)w->reg, JIT_R, jit_platz(v));
    }
    else if (w->ort == JIT_ORT_XMM)
    {
        jit_x_aufnehmen(j, w, (SPF_x64_xmm_e)w->reg, JIT_R, jit_platz(v));
    }
}

static void
jit_in_speicher(JIT_t* j, g32 v)
{
    const JIT_wert_t* w = &j->werte[v];
    if (w->ort == JIT_ORT_REG)
    {
        spf_x64_mov_mr64(&j->kod, JIT_R, jit_platz(v), (SPF_x64_reg_e)w->reg);
    }
    else if (w->ort == JIT_ORT_XMM)
    {
        jit_x_ablegen(j, w, JIT_R, jit_platz(v), (SPF_x64_xmm_e)w->reg);
    }
    else if (w->ort == JIT_ORT_KONSTANTE)
    {
        jit_konstante_speichern(j, JIT_R, jit_platz(v), w->konstante, JIT_A);
    }
}

// Führt die Liste der Werte nach, die beim Befehl `p` leben (start < 2p <= ende)
static void
jit_aktiv_nachführen(JIT_t* j, g32 p)
{
    g32 m = 0;
    for (g32 i = 0; i < j->aktiv_anzahl; ++i)
    {
        if (j->werte[j->aktiv[i]].ende >= 2 * p)
        {
            j->aktiv[m++] = j->aktiv[i];
        }
    }
    j->aktiv_anzahl = m;
    while (j->nächster < j->sortiert_anzahl && j->werte[j->sortiert[j->nächster]].start < 2 * p)
    {
        g32 v = j->sortiert[j->nächster++];
        if (j->werte[v].ende >= 2 * p)
        {
            j->aktiv[j->aktiv_anzahl++] = v;
        }
    }
}

// Werte, die vor dem Verlassen noch ins VM-Register müssen (`laden` unwahr) oder danach wieder heraus
static g32
jit_aktive_sammeln(JIT_t* j, w32 laden, g32** werte)
{
    *werte = jit_anfordern(j, (n64)j->aktiv_anzahl * sizeof(g32));
    g32 anzahl = 0;
    for (g32 i = 0; i < j->aktiv_anzahl; ++i)
    {
        const JIT_wert_t* w = &j->werte[j->aktiv[i]];
        if (laden ? w->ort != JIT_ORT_KONSTANTE : !w->durchschreiben)
        {
            (*werte)[anzahl++] = j->aktiv[i];
        }
    }
    return anzahl;
}

// Marke eines Ausstiegs vor dem laufenden Befehl. `gespeichert`: Alle Werte stehen schon in den VM-Registern.
static g32
jit_ausstieg(JIT_t* j, w32 gespeichert)
{
    if (!gespeichert && j->letzter_ausstieg != NULL && j->letzter_ausstieg->pc == j->pc)
    {
        return j->letzter_ausstieg->marke;
    }
    JIT_ausstieg_t* a = bis_sf_anfügen(j->speicher, &j->ausstiege);
    *a = (JIT_ausstieg_t){
        .marke = spf_x64_kod_marke_neu(&j->kod),
        .pc = j->pc,
        .zurück = (n32)(j->strecke_ende - j->pc),
    };
    if (!gespeichert)
    {
        a->anzahl = jit_aktive_sammeln(j, false, &a->werte);
        j->letzter_ausstieg = a;
    }
    return a->marke;
}

typedef struct JIT_stelle_t
{
    SPF_x64_reg_e basis;
    g32 disp;
} JIT_stelle_t;

// Adresse in `v` für `größe` Bytes, geprüft wie vm_bereich. Benutzt RCX; `zwischen` hält die Adresse, wenn sie
// kein eigenes Register hat.
static JIT_stelle_t
jit_stelle(JIT_t* j, g32 v, n64 größe, SPF_x64_reg_e zwischen)
{
    SPF_vm_jit_t* jit = j->jit;
    const JIT_wert_t* w = jit_wert(j, v);
    n64 fest = 0;
    if (jit_konstante(j, v, &fest))
    {
        n64 versatz = fest - (n64)(uintptr_t)jit->mem;
        if (versatz != 0 && versatz <= jit->mem_größe && größe <= jit->mem_größe - versatz)
        {
            return (JIT_stelle_t){ JIT_MEM, (g32)((g64)versatz - 1) };
        }
    }
    SPF_x64_reg_e reg = jit_holen(j, v, zwischen);
    if (w == NULL || w->platz < größe)
    {
        if (jit->ohne_grenze)
        {
            spf_x64_cmp_rm64(&j->kod, reg, JIT_Z, JIT_Z_FELD(min_adresse));
            spf_x64_jcc_marke(&j->kod, SPF_X64_BED_B, jit_ausstieg(j, false));
        }
        else
        {
            // R13 = mem + 1: Versatz 0 läuft über und fällt mit heraus
            spf_x64_mov_rr(&j->kod, JIT_C, reg);
            spf_x64_sub_rr_breite(&j->kod, 64, JIT_C, JIT_MEM);
            g32 gut = jit->mit_fasern ? spf_x64_kod_marke_neu(&j->kod) : -1;
            spf_x64_alu_ri32(&j->kod, true, SPF_X64_ALU_CMP, JIT_C, (g32)(g64)(jit->mem_größe - größe - 1));
            if (jit->mit_fasern)
            {
                // Lokale Variablen von Fasern liegen hinter diesem Speicher. Die der anderen prüft der Interpreter
                spf_x64_jcc_marke(&j->kod, SPF_X64_BED_BE, gut);
                spf_x64_mov_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(faser_abstand));
                spf_x64_add_rr_breite(&j->kod, 64, JIT_C, reg);
                spf_x64_cmp_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(faser_belegt));
                spf_x64_jcc_marke(&j->kod, SPF_X64_BED_A, jit_ausstieg(j, false));
                spf_x64_lea_rm(&j->kod, JIT_C, JIT_C, (g32)größe);
                spf_x64_cmp_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(faser_belegt));
            }
            spf_x64_jcc_marke(&j->kod, SPF_X64_BED_A, jit_ausstieg(j, false));
            if (jit->mit_fasern)
            {
                spf_x64_kod_marke_setzen(&j->kod, gut);
            }
        }
    }
    return (JIT_stelle_t){ reg, 0 };
}

static g32
jit_breite(SPF_ir_typ_e typ)
{
    switch (typ)
    {
        case SPF_IR_TYP_G8:
        case SPF_IR_TYP_N8:  return 8;
        case SPF_IR_TYP_G16:
        case SPF_IR_TYP_N16: return 16;
        case SPF_IR_TYP_G32:
        case SPF_IR_TYP_N32: return 32;
        default:             return 64;
    }
}

// Bringt die untere Hälfte von `von` in die Form, in der die VM den Typ hält (vorzeichen- oder nullerweitert)
static void
jit_kürzen(JIT_t* j, SPF_ir_typ_e typ, SPF_x64_reg_e nach, SPF_x64_reg_e von)
{
    switch (typ)
    {
        case SPF_IR_TYP_G8:  spf_x64_movsx_r64_r8(&j->kod, nach, von); break;
        case SPF_IR_TYP_G16: spf_x64_movsx_r64_r16(&j->kod, nach, von); break;
        case SPF_IR_TYP_G32: spf_x64_movsxd_r64_r32(&j->kod, nach, von); break;
        case SPF_IR_TYP_N8:  spf_x64_movzx_r64_r8(&j->kod, nach, von); break;
        case SPF_IR_TYP_N16: spf_x64_movzx_r64_r16(&j->kod, nach, von); break;
        case SPF_IR_TYP_N32: spf_x64_mov_r32_r32(&j->kod, nach, von); break;
        default:             spf_x64_mov_rr(&j->kod, nach, von); break;
    }
}

static void
jit_d32_runden(JIT_t* j, SPF_ir_typ_e typ, SPF_x64_xmm_e x)
{
    if (typ == SPF_IR_TYP_D32)
    {
        spf_x64_cvtsd2ss(&j->kod, x, x);
        spf_x64_cvtss2sd(&j->kod, x, x);
    }
}

static void
jit_rechnen(JIT_t* j, const SPF_vm_befehl_t* b)
{
    w32 ist_add = b->op == SPF_IR_OP_ADD || b->op == SPF_IR_OP_ADD_UMBRUCH;
    w32 ist_sub = b->op == SPF_IR_OP_SUB || b->op == SPF_IR_OP_SUB_UMBRUCH;
    w32 umbruch = b->op >= SPF_IR_OP_ADD_UMBRUCH && b->op <= SPF_IR_OP_MUL_UMBRUCH;

    if (spf_ir_typ_ist_dezimal(b->typ) && !umbruch)
    {
        SPF_x64_xmm_e xb = jit_holen_x(j, b->b, JIT_X1);
        SPF_x64_xmm_e ziel = jit_ziel_x(j, b->ziel, JIT_X0);
        if (ziel == xb)
        {
            ziel = JIT_X0;
        }
        SPF_x64_xmm_e xa = jit_holen_x(j, b->a, ziel);
        spf_x64_movaps_xx(&j->kod, ziel, xa);
        if (ist_add) spf_x64_addsd(&j->kod, ziel, xb);
        else if (ist_sub) spf_x64_subsd(&j->kod, ziel, xb);
        else spf_x64_mulsd(&j->kod, ziel, xb);
        jit_d32_runden(j, b->typ, ziel);
        jit_fertig_x(j, b->ziel, ziel);
        return;
    }

    g32 breite = jit_breite(b->typ);
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(b->typ);
    // Typen ohne eigenen Fall rechnet die VM mit 64 Bit und ohne Prüfung
    w32 prüfen = j->jit->überlauf_prüfung && !umbruch &&
        (vorzeichenlos || (b->typ >= SPF_IR_TYP_G8 && b->typ <= SPF_IR_TYP_G64));
    n64 fest = 0;
    w32 b_fest = jit_konstante(j, b->b, &fest) && jit_passt_32((g64)fest);

    if (!prüfen)
    {
        // Schmale Typen: mit 32 oder 64 Bit rechnen und das Ergebnis kürzen
        SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
        const JIT_wert_t* wb = jit_wert(j, b->b);
        if (wb != NULL && wb->ort == JIT_ORT_REG && (SPF_x64_reg_e)wb->reg == ziel)
        {
            ziel = JIT_A;
        }
        if (b_fest && !ist_add && !ist_sub)
        {
            SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
            spf_x64_imul_rri32(&j->kod, ziel, ra, (g32)(g64)fest);
        }
        else
        {
            jit_holen_nach(j, b->a, ziel);
            if (b_fest)
            {
                spf_x64_alu_ri32(&j->kod, true, ist_add ? SPF_X64_ALU_ADD : SPF_X64_ALU_SUB, ziel, (g32)(g64)fest);
            }
            else
            {
                SPF_x64_reg_e rb = jit_holen(j, b->b, JIT_C);
                if (ist_add) spf_x64_add_rr_breite(&j->kod, 64, ziel, rb);
                else if (ist_sub) spf_x64_sub_rr_breite(&j->kod, 64, ziel, rb);
                else spf_x64_imul_rr_breite(&j->kod, 64, ziel, rb);
            }
        }
        if (breite < 64)
        {
            jit_kürzen(j, b->typ, ziel, ziel);
        }
        jit_fertig(j, b->ziel, ziel);
        return;
    }

    // Mit Prüfung in RAX: Beim Ausstieg müssen alle Werte noch unverändert sein
    jit_holen_nach(j, b->a, JIT_A);
    if (b_fest && breite >= 32 && (ist_add || ist_sub))
    {
        spf_x64_alu_ri32(&j->kod, breite == 64, ist_add ? SPF_X64_ALU_ADD : SPF_X64_ALU_SUB, JIT_A, (g32)(g64)fest);
    }
    else
    {
        SPF_x64_reg_e rb = jit_holen(j, b->b, JIT_C);
        if (ist_add) spf_x64_add_rr_breite(&j->kod, breite, JIT_A, rb);
        else if (ist_sub) spf_x64_sub_rr_breite(&j->kod, breite, JIT_A, rb);
        else if (vorzeichenlos) spf_x64_mul_rax_breite(&j->kod, breite, rb);
        else if (breite == 8) spf_x64_imul_r8_rax(&j->kod, rb);
        else spf_x64_imul_rr_breite(&j->kod, breite, JIT_A, rb);
    }
    w32 übertrag = vorzeichenlos && (ist_add || ist_sub);
    spf_x64_jcc_marke(&j->kod, übertrag ? SPF_X64_BED_B : SPF_X64_BED_O, jit_ausstieg(j, false));
    SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
    jit_kürzen(j, b->typ, ziel, JIT_A);
    jit_fertig(j, b->ziel, ziel);
}

static void
jit_teilen(JIT_t* j, const SPF_vm_befehl_t* b)
{
    if (spf_ir_typ_ist_dezimal(b->typ))
    {
        SPF_x64_xmm_e xb = jit_holen_x(j, b->b, JIT_X1);
        spf_x64_xorpd(&j->kod, JIT_X0, JIT_X0);
        spf_x64_ucomisd(&j->kod, xb, JIT_X0);
        g32 weiter = spf_x64_kod_marke_neu(&j->kod);
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_P, weiter); // NaN ist nicht null
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, jit_ausstieg(j, false));
        spf_x64_kod_marke_setzen(&j->kod, weiter);
        spf_x64_movaps_xx(&j->kod, JIT_X0, jit_holen_x(j, b->a, JIT_X0));
        spf_x64_divsd(&j->kod, JIT_X0, xb);
        jit_d32_runden(j, b->typ, JIT_X0);
        jit_fertig_x(j, b->ziel, JIT_X0);
        return;
    }

    w32 rest = b->op == SPF_IR_OP_MOD;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(b->typ);
    n64 fest = 0;
    w32 b_fest = jit_konstante(j, b->b, &fest) && fest != 0 && (vorzeichenlos || fest != ~0ULL);
    if (b_fest && vorzeichenlos && (fest & (fest - 1)) == 0 && fest <= 0x40000000)
    {
        SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
        jit_holen_nach(j, b->a, ziel);
        if (rest)
        {
            spf_x64_and_ri32(&j->kod, ziel, (g32)(fest - 1));
        }
        else
        {
            n8 potenz = (n8)__builtin_ctzll(fest);
            if (potenz > 0) spf_x64_shr_r64_imm8(&j->kod, ziel, potenz);
        }
        jit_fertig(j, b->ziel, ziel);
        return;
    }

    jit_holen_nach(j, b->b, JIT_C);
    if (!b_fest)
    {
        spf_x64_test_rr(&j->kod, JIT_C, JIT_C);
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, jit_ausstieg(j, false));
        if (!vorzeichenlos)
        {
            // Kleinste Zahl durch -1 löst im Prozessor einen Fehler aus: das bleibt Sache des Interpreters
            spf_x64_alu_ri32(&j->kod, true, SPF_X64_ALU_CMP, JIT_C, -1);
            spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, jit_ausstieg(j, false));
        }
    }
    jit_holen_nach(j, b->a, JIT_A);
    // Passen beide ohne Vorzeichen in 32 Bit, ist die kurze Division auf vielen Prozessoren viel schneller
    g32 lang = spf_x64_kod_marke_neu(&j->kod);
    g32 fertig = spf_x64_kod_marke_neu(&j->kod);
    spf_x64_mov_rr(&j->kod, JIT_D, JIT_A);
    spf_x64_or_rr(&j->kod, JIT_D, JIT_C);
    spf_x64_shr_r64_imm8(&j->kod, JIT_D, 32);
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_NE, lang);
    spf_x64_div_r32(&j->kod, JIT_C); // RDX ist hier null
    spf_x64_jmp_marke(&j->kod, fertig);
    spf_x64_kod_marke_setzen(&j->kod, lang);
    if (vorzeichenlos)
    {
        spf_x64_xor_r32_r32(&j->kod, JIT_D, JIT_D);
        spf_x64_div_r64(&j->kod, JIT_C);
    }
    else
    {
        spf_x64_cqo(&j->kod);
        spf_x64_idiv_r64(&j->kod, JIT_C);
    }
    spf_x64_kod_marke_setzen(&j->kod, fertig);
    jit_fertig(j, b->ziel, rest ? JIT_D : JIT_A);
}

static void
jit_sprung(JIT_t* j, g64 pc)
{
    g32 p = (g32)(pc - j->routine->code_start);
    if (p != j->danach)
    {
        spf_x64_jmp_marke(&j->kod, j->info[p].marke);
    }
}

static void
jit_verzweigen(JIT_t* j, SPF_x64_bed_e bed, const SPF_vm_befehl_t* v)
{
    g32 dann = (g32)(v->b - j->routine->code_start);
    g32 sonst = (g32)(v->imm_ganz - j->routine->code_start);
    if (dann == j->danach)
    {
        spf_x64_jcc_marke(&j->kod, (SPF_x64_bed_e)((g32)bed ^ 1), j->info[sonst].marke);
        return;
    }
    spf_x64_jcc_marke(&j->kod, bed, j->info[dann].marke);
    if (sonst != j->danach)
    {
        spf_x64_jmp_marke(&j->kod, j->info[sonst].marke);
    }
}

// Liefert wahr, wenn der folgende Sprung gleich mit ausgegeben ist
static w32
jit_vergleichen(JIT_t* j, const SPF_vm_befehl_t* b)
{
    SPF_ir_typ_e typ = (SPF_ir_typ_e)b->imm_ganz;
    const JIT_wert_t* w = jit_wert(j, b->ziel);
    const SPF_vm_befehl_t* v = j->pc + 1 < j->n && !j->info[j->pc + 1].block_anfang ? j->bef[j->pc + 1] : NULL;
    w32 verschmelzen = v != NULL && v->op == SPF_IR_OP_VERZWEIGUNG && v->a == b->ziel &&
        w != NULL && w->liest == 1 && w->schreibt == 1;
    SPF_x64_bed_e bed = SPF_X64_BED_E;
    w32 nur_geordnet = false;   // Gleich: NaN ist nie gleich
    w32 auch_ungeordnet = false; // Ungleich: NaN ist immer ungleich

    if (spf_ir_typ_ist_dezimal(typ))
    {
        // »ja« und »jae« sind bei NaN unwahr; für < und <= tauschen die Operanden die Plätze
        w32 tauschen = b->op == SPF_IR_OP_KLEINER || b->op == SPF_IR_OP_KLEINER_GLEICH;
        SPF_x64_xmm_e xa = jit_holen_x(j, b->a, JIT_X0);
        SPF_x64_xmm_e xb = jit_holen_x(j, b->b, JIT_X1);
        spf_x64_ucomisd(&j->kod, tauschen ? xb : xa, tauschen ? xa : xb);
        switch (b->op)
        {
            case SPF_IR_OP_GLEICH:         bed = SPF_X64_BED_E; nur_geordnet = true; break;
            case SPF_IR_OP_UNGLEICH:       bed = SPF_X64_BED_NE; auch_ungeordnet = true; break;
            case SPF_IR_OP_KLEINER:
            case SPF_IR_OP_GRÖSSER:        bed = SPF_X64_BED_A; break;
            default:                       bed = SPF_X64_BED_AE; break;
        }
    }
    else
    {
        n64 fest = 0;
        SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
        if (jit_konstante(j, b->b, &fest) && jit_passt_32((g64)fest))
        {
            if (fest == 0) spf_x64_test_rr(&j->kod, ra, ra);
            else spf_x64_alu_ri32(&j->kod, true, SPF_X64_ALU_CMP, ra, (g32)(g64)fest);
        }
        else
        {
            spf_x64_cmp_rr(&j->kod, ra, jit_holen(j, b->b, JIT_C));
        }
        w32 ohne = spf_ir_typ_ist_vorzeichenlos(typ) || typ == SPF_IR_TYP_ZEIGER;
        switch (b->op)
        {
            case SPF_IR_OP_GLEICH:         bed = SPF_X64_BED_E; break;
            case SPF_IR_OP_UNGLEICH:       bed = SPF_X64_BED_NE; break;
            case SPF_IR_OP_KLEINER:        bed = ohne ? SPF_X64_BED_B : SPF_X64_BED_L; break;
            case SPF_IR_OP_KLEINER_GLEICH: bed = ohne ? SPF_X64_BED_BE : SPF_X64_BED_LE; break;
            case SPF_IR_OP_GRÖSSER:        bed = ohne ? SPF_X64_BED_A : SPF_X64_BED_G; break;
            default:                       bed = ohne ? SPF_X64_BED_AE : SPF_X64_BED_GE; break;
        }
    }

    if (verschmelzen && !nur_geordnet && !auch_ungeordnet)
    {
        jit_verzweigen(j, bed, v);
        return true;
    }
    spf_x64_setcc_r8(&j->kod, bed, JIT_A);
    if (nur_geordnet || auch_ungeordnet)
    {
        spf_x64_setcc_r8(&j->kod, nur_geordnet ? SPF_X64_BED_NP : SPF_X64_BED_P, JIT_C);
        if (nur_geordnet) spf_x64_and_rr(&j->kod, JIT_A, JIT_C);
        else spf_x64_or_rr(&j->kod, JIT_A, JIT_C);
    }
    spf_x64_movzx_r64_r8(&j->kod, JIT_A, JIT_A);
    if (verschmelzen)
    {
        spf_x64_test_rr(&j->kod, JIT_A, JIT_A);
        jit_verzweigen(j, SPF_X64_BED_NE, v);
        return true;
    }
    jit_fertig(j, b->ziel, JIT_A);
    return false;
}

static void
jit_wandeln(JIT_t* j, const SPF_vm_befehl_t* b)
{
    SPF_ir_typ_e von = (SPF_ir_typ_e)b->imm_ganz;
    SPF_ir_typ_e nach = b->typ;
    if (spf_ir_typ_ist_dezimal(nach))
    {
        SPF_x64_xmm_e ziel = jit_ziel_x(j, b->ziel, JIT_X0);
        if (spf_ir_typ_ist_dezimal(von))
        {
            spf_x64_movaps_xx(&j->kod, ziel, jit_holen_x(j, b->a, ziel));
        }
        else
        {
            SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
            if (spf_ir_typ_ist_vorzeichenlos(von))
            {
                // Ab 2^63 kennt der Prozessor keinen Befehl dafür
                spf_x64_test_rr(&j->kod, ra, ra);
                spf_x64_jcc_marke(&j->kod, SPF_X64_BED_S, jit_ausstieg(j, false));
            }
            spf_x64_xorpd(&j->kod, ziel, ziel);
            spf_x64_cvtsi2sd_xr(&j->kod, ziel, ra);
        }
        jit_d32_runden(j, nach, ziel);
        jit_fertig_x(j, b->ziel, ziel);
        return;
    }
    if (nach == SPF_IR_TYP_BOOL)
    {
        if (spf_ir_typ_ist_dezimal(von))
        {
            SPF_x64_xmm_e xa = jit_holen_x(j, b->a, JIT_X1);
            spf_x64_xorpd(&j->kod, JIT_X0, JIT_X0);
            spf_x64_ucomisd(&j->kod, xa, JIT_X0);
            spf_x64_setcc_r8(&j->kod, SPF_X64_BED_NE, JIT_A);
            spf_x64_setcc_r8(&j->kod, SPF_X64_BED_P, JIT_C);
            spf_x64_or_rr(&j->kod, JIT_A, JIT_C);
        }
        else
        {
            SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
            spf_x64_test_rr(&j->kod, ra, ra);
            spf_x64_setcc_r8(&j->kod, SPF_X64_BED_NE, JIT_A);
        }
        spf_x64_movzx_r64_r8(&j->kod, JIT_A, JIT_A);
        jit_fertig(j, b->ziel, JIT_A);
        return;
    }
    SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
    if (spf_ir_typ_ist_dezimal(von))
    {
        spf_x64_cvttsd2si_rx(&j->kod, JIT_A, jit_holen_x(j, b->a, JIT_X0));
        jit_kürzen(j, nach, ziel, JIT_A);
    }
    else
    {
        jit_kürzen(j, nach, ziel, jit_holen(j, b->a, JIT_A));
    }
    jit_fertig(j, b->ziel, ziel);
}

static void
jit_laden(JIT_t* j, const SPF_vm_befehl_t* b)
{
    JIT_stelle_t s = jit_stelle(j, b->a, (n64)spf_ir_typ_byte_größe(b->typ), JIT_A);
    if (spf_ir_typ_ist_bündel(b->typ))
    {
        SPF_x64_xmm_e x = jit_ziel_x(j, b->ziel, JIT_X0);
        spf_x64_movups_xm(&j->kod, x, s.basis, s.disp);
        jit_fertig_x(j, b->ziel, x);
        return;
    }
    if (spf_ir_typ_ist_dezimal(b->typ))
    {
        SPF_x64_xmm_e x = jit_ziel_x(j, b->ziel, JIT_X0);
        if (b->typ == SPF_IR_TYP_D32)
        {
            spf_x64_movss_xm(&j->kod, x, s.basis, s.disp);
            spf_x64_cvtss2sd(&j->kod, x, x);
        }
        else
        {
            spf_x64_movsd_xm(&j->kod, x, s.basis, s.disp);
        }
        jit_fertig_x(j, b->ziel, x);
        return;
    }
    SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
    switch (b->typ)
    {
        case SPF_IR_TYP_BOOL:
            spf_x64_movzx_rm8(&j->kod, JIT_A, s.basis, s.disp);
            spf_x64_test_rr(&j->kod, JIT_A, JIT_A);
            spf_x64_setcc_r8(&j->kod, SPF_X64_BED_NE, JIT_A);
            spf_x64_movzx_r64_r8(&j->kod, ziel, JIT_A);
            break;
        case SPF_IR_TYP_G8:  spf_x64_movsx_rm8(&j->kod, ziel, s.basis, s.disp); break;
        case SPF_IR_TYP_N8:  spf_x64_movzx_rm8(&j->kod, ziel, s.basis, s.disp); break;
        case SPF_IR_TYP_G16: spf_x64_movsx_rm16(&j->kod, ziel, s.basis, s.disp); break;
        case SPF_IR_TYP_N16: spf_x64_movzx_rm16(&j->kod, ziel, s.basis, s.disp); break;
        case SPF_IR_TYP_G32: spf_x64_movsxd_rm32(&j->kod, ziel, s.basis, s.disp); break;
        case SPF_IR_TYP_N32: spf_x64_mov_rm32_zext(&j->kod, ziel, s.basis, s.disp); break;
        default:             spf_x64_mov_rm64(&j->kod, ziel, s.basis, s.disp); break;
    }
    jit_fertig(j, b->ziel, ziel);
}

static void jit_ablegen(JIT_t* j, g32 v, SPF_x64_reg_e basis, g32 disp);

static void
jit_speichern(JIT_t* j, const SPF_vm_befehl_t* b)
{
    JIT_stelle_t s = jit_stelle(j, b->a, (n64)spf_ir_typ_byte_größe(b->typ), JIT_A);
    if (spf_ir_typ_ist_bündel(b->typ))
    {
        jit_ablegen(j, b->b, s.basis, s.disp);
        return;
    }
    if (spf_ir_typ_ist_dezimal(b->typ))
    {
        // RAX hält vielleicht die Adresse: ein Wert ohne XMM-Register kommt nie von dort
        const JIT_wert_t* w = jit_wert(j, b->b);
        SPF_x64_xmm_e x = JIT_X0;
        if (w != NULL && (w->ort == JIT_ORT_REG || w->ort == JIT_ORT_KONSTANTE))
        {
            spf_x64_movq_xr(&j->kod, x, jit_holen(j, b->b, JIT_D));
        }
        else
        {
            x = jit_holen_x(j, b->b, JIT_X0);
        }
        if (b->typ == SPF_IR_TYP_D32)
        {
            spf_x64_cvtsd2ss(&j->kod, JIT_X0, x);
            spf_x64_movss_mx(&j->kod, s.basis, s.disp, JIT_X0);
        }
        else
        {
            spf_x64_movsd_mx(&j->kod, s.basis, s.disp, x);
        }
        return;
    }
    n64 fest = 0;
    g32 breite = jit_breite(b->typ);
    if (b->typ != SPF_IR_TYP_BOOL && breite >= 32 && jit_konstante(j, b->b, &fest) &&
        (breite == 32 || jit_passt_32((g64)fest)))
    {
        spf_x64_mov_mi32(&j->kod, breite == 64, s.basis, s.disp, (g32)(n32)fest);
        return;
    }
    SPF_x64_reg_e rb = jit_holen(j, b->b, JIT_D);
    if (b->typ == SPF_IR_TYP_BOOL)
    {
        spf_x64_test_rr(&j->kod, rb, rb);
        spf_x64_setcc_r8(&j->kod, SPF_X64_BED_NE, JIT_D);
        spf_x64_mov_mr8(&j->kod, s.basis, s.disp, JIT_D);
        return;
    }
    switch (breite)
    {
        case 8:  spf_x64_mov_mr8(&j->kod, s.basis, s.disp, rb); break;
        case 16: spf_x64_mov_mr16(&j->kod, s.basis, s.disp, rb); break;
        case 32: spf_x64_mov_mr32(&j->kod, s.basis, s.disp, rb); break;
        default: spf_x64_mov_mr64(&j->kod, s.basis, s.disp, rb); break;
    }
}

// Nullt `größe` Bytes; benutzt RCX und XMM0
static void
jit_nullen(JIT_t* j, JIT_stelle_t s, n64 größe)
{
    if (größe < 16)
    {
        g32 disp = s.disp;
        for (; größe >= 8; größe -= 8, disp += 8) spf_x64_mov_mi32(&j->kod, true, s.basis, disp, 0);
        for (; größe >= 4; größe -= 4, disp += 4) spf_x64_mov_mi32(&j->kod, false, s.basis, disp, 0);
        if (größe > 0)
        {
            spf_x64_xor_r32_r32(&j->kod, JIT_C, JIT_C);
            for (; größe > 0; --größe, ++disp) spf_x64_mov_mr8(&j->kod, s.basis, disp, JIT_C);
        }
        return;
    }
    spf_x64_xorpd(&j->kod, JIT_X0, JIT_X0);
    n64 rest = größe % 16;
    if (größe > JIT_MAX_NULLEN)
    {
        spf_x64_lea_rm(&j->kod, JIT_C, s.basis, s.disp);
        spf_x64_mov_ri64(&j->kod, JIT_D, (g64)(größe / 16));
        g32 schleife = spf_x64_kod_marke_neu(&j->kod);
        spf_x64_kod_marke_setzen(&j->kod, schleife);
        spf_x64_movups_mx(&j->kod, JIT_C, 0, JIT_X0);
        spf_x64_add_ri32(&j->kod, JIT_C, 16);
        spf_x64_sub_ri32(&j->kod, JIT_D, 1);
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_NE, schleife);
        if (rest > 0)
        {
            spf_x64_movups_mx(&j->kod, JIT_C, (g32)rest - 16, JIT_X0);
        }
        return;
    }
    for (n64 i = 0; i + 16 <= größe; i += 16)
    {
        spf_x64_movups_mx(&j->kod, s.basis, s.disp + (g32)i, JIT_X0);
    }
    if (rest > 0)
    {
        spf_x64_movups_mx(&j->kod, s.basis, s.disp + (g32)größe - 16, JIT_X0);
    }
}

static void
jit_kopieren(JIT_t* j, const SPF_vm_befehl_t* b)
{
    n64 größe = b->imm_ganz > 0 ? (n64)b->imm_ganz : 0;
    if (größe == 0)
    {
        return;
    }
    JIT_stelle_t ziel = jit_stelle(j, b->a, größe, JIT_A);
    JIT_stelle_t quelle = jit_stelle(j, b->b, größe, JIT_D);
    // Bis 32 Byte: alles lesen, dann alles schreiben, wie memmove. Der zweite Griff überlappt den ersten.
    if (größe <= 16)
    {
        g32 teil = größe >= 16 ? 16 : größe >= 8 ? 8 : größe >= 4 ? 4 : größe >= 2 ? 2 : 1;
        g32 zweiter = (g32)größe - teil;
        if (teil == 16)
        {
            spf_x64_movups_xm(&j->kod, JIT_X0, quelle.basis, quelle.disp);
            spf_x64_movups_mx(&j->kod, ziel.basis, ziel.disp, JIT_X0);
            return;
        }
        // Erst in RCX, der zweite Griff darf die Quelladresse in RDX überschreiben
        SPF_x64_reg_e regs[2] = { JIT_C, JIT_D };
        g32 versätze[2] = { 0, zweiter };
        for (g32 k = 0; k < (zweiter > 0 ? 2 : 1); ++k)
        {
            switch (teil)
            {
                case 8:  spf_x64_mov_rm64(&j->kod, regs[k], quelle.basis, quelle.disp + versätze[k]); break;
                case 4:  spf_x64_mov_rm32_zext(&j->kod, regs[k], quelle.basis, quelle.disp + versätze[k]); break;
                case 2:  spf_x64_movzx_rm16(&j->kod, regs[k], quelle.basis, quelle.disp + versätze[k]); break;
                default: spf_x64_movzx_rm8(&j->kod, regs[k], quelle.basis, quelle.disp + versätze[k]); break;
            }
        }
        for (g32 k = 0; k < (zweiter > 0 ? 2 : 1); ++k)
        {
            switch (teil)
            {
                case 8:  spf_x64_mov_mr64(&j->kod, ziel.basis, ziel.disp + versätze[k], regs[k]); break;
                case 4:  spf_x64_mov_mr32(&j->kod, ziel.basis, ziel.disp + versätze[k], regs[k]); break;
                case 2:  spf_x64_mov_mr16(&j->kod, ziel.basis, ziel.disp + versätze[k], regs[k]); break;
                default: spf_x64_mov_mr8(&j->kod, ziel.basis, ziel.disp + versätze[k], regs[k]); break;
            }
        }
        return;
    }
    if (größe > 32)
    {
        // Aufsteigend in Stücken geht nur, wenn das Ziel nicht in der Quelle beginnt
        spf_x64_lea_rm(&j->kod, JIT_C, ziel.basis, ziel.disp);
        if (quelle.disp != 0)
        {
            spf_x64_sub_ri32(&j->kod, JIT_C, quelle.disp);
        }
        spf_x64_sub_rr_breite(&j->kod, 64, JIT_C, quelle.basis);
        spf_x64_alu_ri32(&j->kod, true, SPF_X64_ALU_CMP, JIT_C, (g32)größe);
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_B, jit_ausstieg(j, false));
    }
    spf_x64_movups_xm(&j->kod, JIT_X1, quelle.basis, quelle.disp + (g32)größe - 16);
    for (n64 i = 0; i + 16 < größe; i += 16)
    {
        spf_x64_movups_xm(&j->kod, JIT_X0, quelle.basis, quelle.disp + (g32)i);
        spf_x64_movups_mx(&j->kod, ziel.basis, ziel.disp + (g32)i, JIT_X0);
    }
    spf_x64_movups_mx(&j->kod, ziel.basis, ziel.disp + (g32)größe - 16, JIT_X1);
}

static void
jit_alloka(JIT_t* j, const SPF_vm_befehl_t* b)
{
    n64 größe = b->imm_ganz > 0 ? (n64)b->imm_ganz : 8;
    spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(sp));
    spf_x64_add_ri32(&j->kod, JIT_A, 7);
    spf_x64_and_ri32(&j->kod, JIT_A, -8);
    spf_x64_lea_rm(&j->kod, JIT_C, JIT_A, (g32)größe);
    spf_x64_cmp_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(sp_grenze));
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_A, jit_ausstieg(j, false));
    spf_x64_mov_mr64(&j->kod, JIT_Z, JIT_Z_FELD(sp), JIT_C);
    spf_x64_lea_rmi(&j->kod, JIT_A, JIT_MEM, JIT_A, 1, -1);
    jit_nullen(j, (JIT_stelle_t){ JIT_A, 0 }, größe);
    jit_fertig(j, b->ziel, JIT_A);
}

static void
jit_atomar(JIT_t* j, const SPF_vm_befehl_t* b)
{
    g32 größe = (g32)spf_ir_typ_byte_größe(b->typ);
    w32 breit = größe == 8;
    JIT_stelle_t s = jit_stelle(j, b->a, (n64)größe, JIT_A);
    spf_x64_lea_rm(&j->kod, JIT_C, s.basis, s.disp);
    spf_x64_mov_rr(&j->kod, JIT_D, JIT_C);
    spf_x64_and_ri32(&j->kod, JIT_D, größe - 1);
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_NE, jit_ausstieg(j, false));

    SPF_x64_reg_e alt = JIT_D;
    switch (b->op)
    {
        case SPF_IR_OP_ATOMAR_LADEN:
            if (breit) spf_x64_mov_rm64(&j->kod, JIT_D, JIT_C, 0);
            else spf_x64_mov_rm32_zext(&j->kod, JIT_D, JIT_C, 0);
            break;
        case SPF_IR_OP_ATOMAR_SPEICHERN:
            jit_holen_nach(j, b->b, JIT_D);
            spf_x64_xchg_mr(&j->kod, breit, JIT_C, JIT_D);
            return;
        case SPF_IR_OP_ATOMAR_ADDIEREN:
            jit_holen_nach(j, b->b, JIT_D);
            spf_x64_lock_xadd_mr(&j->kod, breit, JIT_C, JIT_D);
            break;
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
            jit_holen_nach(j, b->b, JIT_D);
            spf_x64_xchg_mr(&j->kod, breit, JIT_C, JIT_D);
            break;
        default:
            jit_holen_nach(j, b->b, JIT_A);
            jit_holen_nach(j, jit_argument(j, b, 0), JIT_D);
            spf_x64_lock_cmpxchg_mr(&j->kod, breit, JIT_C, JIT_D);
            alt = JIT_A;
            break;
    }
    if (!breit)
    {
        if (spf_ir_typ_ist_vorzeichenlos(b->typ)) spf_x64_mov_r32_r32(&j->kod, alt, alt);
        else spf_x64_movsxd_r64_r32(&j->kod, alt, alt);
    }
    jit_fertig(j, b->ziel, alt);
}

// Kopiert einen Wert nach [basis + disp]
static void
jit_ablegen(JIT_t* j, g32 v, SPF_x64_reg_e basis, g32 disp)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w != NULL && w->ort == JIT_ORT_XMM)
    {
        jit_x_ablegen(j, w, basis, disp, (SPF_x64_xmm_e)w->reg);
    }
    else if (w != NULL && w->klasse >= JIT_KLASSE_BÜNDEL)
    {
        spf_x64_movups_xm(&j->kod, JIT_X0, JIT_R, jit_platz(v));
        spf_x64_movups_mx(&j->kod, basis, disp, JIT_X0);
    }
    else if (w != NULL && w->ort == JIT_ORT_KONSTANTE)
    {
        jit_konstante_speichern(j, basis, disp, w->konstante, JIT_C);
    }
    else
    {
        spf_x64_mov_mr64(&j->kod, basis, disp, jit_holen(j, v, JIT_C));
    }
}

// Holt einen Wert aus [basis + disp]
static void
jit_aufnehmen(JIT_t* j, g32 v, SPF_x64_reg_e basis, g32 disp)
{
    const JIT_wert_t* w = jit_wert(j, v);
    if (w == NULL || w->ort == JIT_ORT_KEINER)
    {
        return;
    }
    if (w->ort == JIT_ORT_XMM)
    {
        jit_x_aufnehmen(j, w, (SPF_x64_xmm_e)w->reg, basis, disp);
        jit_fertig_x(j, v, (SPF_x64_xmm_e)w->reg);
    }
    else if (w->klasse >= JIT_KLASSE_BÜNDEL)
    {
        spf_x64_movups_xm(&j->kod, JIT_X0, basis, disp);
        spf_x64_movups_mx(&j->kod, JIT_R, jit_platz(v), JIT_X0);
    }
    else
    {
        SPF_x64_reg_e reg = jit_ziel_reg(j, v, JIT_C);
        spf_x64_mov_rm64(&j->kod, reg, basis, disp);
        jit_fertig(j, v, reg);
    }
}

// Kopiert Wert `von` nach Wert `nach` (Blockparameter oder KOPIE)
static void
jit_bewegen(JIT_t* j, g32 nach, g32 von)
{
    const JIT_wert_t* n = jit_wert(j, nach);
    const JIT_wert_t* v = jit_wert(j, von);
    if (n == NULL || v == NULL || n->ort == JIT_ORT_KEINER || n->ort == JIT_ORT_KONSTANTE || nach == von)
    {
        return;
    }
    if (n->klasse >= JIT_KLASSE_BÜNDEL)
    {
        if (v->ort == JIT_ORT_XMM) jit_fertig_x(j, nach, (SPF_x64_xmm_e)v->reg);
        else jit_aufnehmen(j, nach, JIT_R, jit_platz(von));
    }
    else if (n->ort == JIT_ORT_XMM)
    {
        jit_fertig_x(j, nach, jit_holen_x(j, von, (SPF_x64_xmm_e)n->reg));
    }
    else if (v->ort == JIT_ORT_XMM)
    {
        jit_fertig_x(j, nach, (SPF_x64_xmm_e)v->reg);
    }
    else if (n->ort == JIT_ORT_REG)
    {
        jit_fertig(j, nach, jit_holen(j, von, (SPF_x64_reg_e)n->reg));
    }
    else
    {
        jit_ablegen(j, von, JIT_R, jit_platz(nach));
    }
}

static w32
jit_gleicher_ort(const JIT_wert_t* a, const JIT_wert_t* b)
{
    if (a == b)
    {
        return true;
    }
    return a->ort == b->ort && (a->ort == JIT_ORT_REG || a->ort == JIT_ORT_XMM) && a->reg == b->reg;
}

// Alle Blockparameter gleichzeitig: Eine Kopie ist an der Reihe, wenn niemand mehr ihr Ziel liest. Bleiben nur
// Kreise übrig, wandert eine Quelle vorher in die Zwischenregister hinter den IR-Werten.
static void
jit_parallel(JIT_t* j, g32 p)
{
    g32 anzahl = j->info[p].länge;
    g32* von = jit_anfordern(j, (n64)anzahl * sizeof(g32));
    g32* nach = jit_anfordern(j, (n64)anzahl * sizeof(g32));
    g32 offen = 0;
    for (g32 k = 0; k < anzahl; ++k)
    {
        g32 quelle = j->bef[p + k]->a;
        g32 ziel = j->bef[p + anzahl + k]->ziel;
        const JIT_wert_t* z = jit_wert(j, ziel);
        const JIT_wert_t* q = jit_wert(j, quelle);
        if (z == NULL || q == NULL || z->ort == JIT_ORT_KEINER)
        {
            continue;
        }
        if (jit_gleicher_ort(z, q))
        {
            // Schon am richtigen Platz; nur die Kopie im VM-Register fehlt vielleicht
            if (z != q && z->durchschreiben)
            {
                jit_in_speicher(j, ziel);
            }
            continue;
        }
        von[offen] = quelle;
        nach[offen] = ziel;
        ++offen;
    }
    g32 zwischen = j->ir_werte;
    while (offen > 0)
    {
        w32 fortschritt = false;
        for (g32 k = 0; k < offen; ++k)
        {
            const JIT_wert_t* z = jit_wert(j, nach[k]);
            w32 gelesen = false;
            for (g32 m = 0; m < offen && !gelesen; ++m)
            {
                gelesen = m != k && von[m] >= 0 && von[m] < j->ir_werte && jit_gleicher_ort(z, jit_wert(j, von[m]));
            }
            if (gelesen)
            {
                continue;
            }
            if (von[k] >= j->ir_werte)
            {
                jit_aufnehmen(j, nach[k], JIT_R, jit_platz(von[k]));
            }
            else
            {
                jit_bewegen(j, nach[k], von[k]);
            }
            --offen;
            von[k] = von[offen];
            nach[k] = nach[offen];
            fortschritt = true;
            --k;
        }
        if (!fortschritt)
        {
            g32 quelle = von[0];
            jit_ablegen(j, quelle, JIT_R, jit_platz(zwischen));
            for (g32 m = 0; m < offen; ++m)
            {
                if (von[m] == quelle)
                {
                    von[m] = zwischen;
                }
            }
            ++zwischen;
        }
    }
}

// Führt einen Befehl für den Maschinencode aus, dem ein C-Aufruf genügt; alle Operanden stehen in den
// VM-Registern. 0: Der Interpreter soll ihn wiederholen und den Fehler melden.
static g32
vm_jit_hilfe(SPF_vm_jit_zustand_t* z, const SPF_vm_befehl_t* bef, SPF_vm_wert_t* regs)
{
    SPF_vm_jit_t* jit = z->jit;
    n64 grenze = jit->ohne_grenze ? SPF_VM_OHNE_GRENZE : jit->mem_größe;
    SPF_ir_typ_e typ = jit_ist_vergleich(bef->op) ? (SPF_ir_typ_e)bef->imm_ganz : bef->typ;
    const char* fehler = NULL;
    if (spf_ir_typ_ist_128(typ) &&
        vm_128_ausführen(bef->op, typ, regs, bef->ziel, bef->a, bef->b, jit->überlauf_prüfung, &fehler))
    {
        return fehler == NULL;
    }
    if (spf_ir_typ_ist_bündel(typ) &&
        vm_bündel_ausführen(jit->prog, bef, typ, regs, jit->überlauf_prüfung, &fehler))
    {
        return fehler == NULL;
    }
    switch (bef->op)
    {
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BITS:
            vm_bündel_auslesen(bef, regs);
            return 1;
        case SPF_IR_OP_WANDELN:
            regs[bef->ziel] = vm_wert_wandeln(regs[bef->a], (SPF_ir_typ_e)bef->imm_ganz, bef->typ);
            return 1;
        case SPF_IR_OP_LADEN:
            return vm_speicher_lesen(jit->mem, grenze, z->bereiche, regs[bef->a].n, bef->typ, &regs[bef->ziel]);
        case SPF_IR_OP_SPEICHERN:
            return vm_speicher_schreiben(jit->mem, grenze, z->bereiche, regs[bef->a].n, bef->typ, regs[bef->b]);
        default:
            return vm_block_befehl(jit->prog, jit->mem, grenze, z->bereiche, bef, regs) == NULL;
    }
}

static void
jit_hilfe_rufen(JIT_t* j, const SPF_vm_befehl_t* b)
{
    for (g32 i = 0; i < j->aktiv_anzahl; ++i)
    {
        if (!j->werte[j->aktiv[i]].durchschreiben)
        {
            jit_in_speicher(j, j->aktiv[i]);
        }
    }
    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;
    g32 (*fn)(SPF_vm_jit_zustand_t*, const SPF_vm_befehl_t*, SPF_vm_wert_t*) = vm_jit_hilfe;
    n64 adresse = 0;
    memcpy(&adresse, &fn, sizeof(adresse));
    spf_x64_mov_rr(&j->kod, win ? SPF_X64_RCX : SPF_X64_RDI, JIT_Z);
    spf_x64_mov_ri64(&j->kod, win ? SPF_X64_RDX : SPF_X64_RSI, (g64)(uintptr_t)b);
    spf_x64_mov_rr(&j->kod, win ? SPF_X64_R8 : SPF_X64_RDX, JIT_R);
    spf_x64_mov_ri64(&j->kod, JIT_A, (g64)adresse);
    spf_x64_call_r64(&j->kod, JIT_A);
    spf_x64_test_rr(&j->kod, JIT_A, JIT_A);
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, jit_ausstieg(j, true));

    // Danach leben die Werte des nächsten Befehls; nur was der C-Aufruf zerstört hat, kommt aus dem VM-Register
    g32 ziel = jit_ziel(b);
    for (g32 i = 0; i < j->aktiv_anzahl; ++i)
    {
        const JIT_wert_t* w = &j->werte[j->aktiv[i]];
        w32 erhalten = w->ort == JIT_ORT_REG
            ? w->reg == SPF_X64_RBX || w->reg == SPF_X64_RBP || (win && (w->reg == SPF_X64_RSI || w->reg == SPF_X64_RDI))
            : w->ort == JIT_ORT_XMM && win && w->reg >= SPF_X64_XMM6;
        if (w->ende > 2 * j->pc && !erhalten && j->aktiv[i] != ziel)
        {
            jit_in_register(j, j->aktiv[i]);
        }
    }
    if (jit_wert(j, ziel) != NULL)
    {
        jit_in_register(j, ziel);
    }
}

static void
jit_aufrufen(JIT_t* j, const SPF_vm_befehl_t* b)
{
    SPF_vm_jit_t* jit = j->jit;
    g32 register_anzahl = j->routine->register_anzahl;
    g32 rahmen_platz = (register_anzahl + b->arg_anzahl) * 16;
    w32 indirekt = b->op == SPF_IR_OP_AUFRUF_INDIREKT;
    const SPF_vm_jit_routine_t* ziel = indirekt ? NULL : &jit->routinen[b->imm_ganz];
    g32 ausstieg = jit_ausstieg(j, false);

    if (indirekt)
    {
        // Wie im Interpreter: gültiger Routinenwert, gültige Nummer; Fremdes und falsche Argumentzahl steigen aus
        SPF_x64_reg_e wert = jit_holen(j, b->a, JIT_A);
        if (b->imm_ganz == 1)
        {
            spf_x64_mov_rr(&j->kod, JIT_C, wert);
            spf_x64_shr_r64_imm8(&j->kod, JIT_C, 62);
            spf_x64_and_ri32(&j->kod, JIT_C, 1);
            spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, ausstieg);
        }
        spf_x64_mov_r32_r32(&j->kod, JIT_A, wert);
        spf_x64_alu_ri32(&j->kod, true, SPF_X64_ALU_CMP, JIT_A, (g32)bis_sf_anzahl(&j->prog->routinen));
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_AE, ausstieg);
        spf_x64_shl_r64_imm8(&j->kod, JIT_A, 5);
        spf_x64_mov_ri64(&j->kod, JIT_D, (g64)(uintptr_t)jit->routinen);
        spf_x64_add_rr_breite(&j->kod, 64, JIT_D, JIT_A);
        spf_x64_movsxd_rm32(&j->kod, JIT_C, JIT_D, (g32)offsetof(SPF_vm_jit_routine_t, parameter_anzahl));
        spf_x64_alu_ri32(&j->kod, true, SPF_X64_ALU_CMP, JIT_C, b->arg_anzahl);
        spf_x64_jcc_marke(&j->kod, SPF_X64_BED_NE, ausstieg);
        spf_x64_movsxd_rm32(&j->kod, JIT_C, JIT_D, (g32)offsetof(SPF_vm_jit_routine_t, register_anzahl));
        spf_x64_shl_r64_imm8(&j->kod, JIT_C, 4);
        spf_x64_lea_rmi(&j->kod, JIT_C, JIT_R, JIT_C, 1, rahmen_platz);
    }
    else
    {
        spf_x64_lea_rm(&j->kod, JIT_C, JIT_R, rahmen_platz + ziel->register_anzahl * 16);
    }
    spf_x64_cmp_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(reg_ende));
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_AE, ausstieg);
    spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rahmen));
    spf_x64_lea_rm(&j->kod, JIT_C, JIT_A, 2 * JIT_RAHMEN);
    spf_x64_cmp_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(rahmen_ende));
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_A, ausstieg);

    for (g32 k = 0; k < b->arg_anzahl; ++k)
    {
        jit_ablegen(j, jit_argument(j, b, k), JIT_R, (register_anzahl + k) * 16);
    }

    // Eigener Rahmen: wo es weitergeht, für den Interpreter und für den Maschinencode
    spf_x64_mov_mi32(&j->kod, false, JIT_A, JIT_RA_FELD(pc), j->routine->code_start + j->pc + 1);
    g32 fortsetzung = spf_x64_kod_marke_neu(&j->kod);
    j->eintritt_marken[j->pc + 1] = fortsetzung; // setzt jit_ausgeben beim nächsten Befehl
    spf_x64_lea_marke(&j->kod, JIT_C, fortsetzung);
    spf_x64_mov_mr64(&j->kod, JIT_A, JIT_RA_FELD(jit_fortsetzung), JIT_C);

    // Neuer Rahmen
    spf_x64_mov_rm32_zext(&j->kod, JIT_C, JIT_A, JIT_RA_FELD(reg_basis));
    spf_x64_add_ri32(&j->kod, JIT_C, register_anzahl);
    spf_x64_mov_mr32(&j->kod, JIT_A, JIT_RAHMEN + JIT_RA_FELD(param_basis), JIT_C);
    spf_x64_add_ri32(&j->kod, JIT_C, b->arg_anzahl);
    spf_x64_mov_mr32(&j->kod, JIT_A, JIT_RAHMEN + JIT_RA_FELD(reg_basis), JIT_C);
    spf_x64_mov_mi32(&j->kod, false, JIT_A, JIT_RAHMEN + JIT_RA_FELD(param_anzahl), b->arg_anzahl);
    spf_x64_mov_mi32(&j->kod, false, JIT_A, JIT_RAHMEN + JIT_RA_FELD(rückgabe_reg), b->ziel);
    spf_x64_mov_rm64(&j->kod, JIT_C, JIT_Z, JIT_Z_FELD(sp));
    spf_x64_mov_mr64(&j->kod, JIT_A, JIT_RAHMEN + JIT_RA_FELD(sp_vorher), JIT_C);
    spf_x64_mov_rm64(&j->kod, JIT_C, JIT_A, JIT_RA_FELD(umgebung_adr));
    spf_x64_mov_mr64(&j->kod, JIT_A, JIT_RAHMEN + JIT_RA_FELD(umgebung_adr), JIT_C);
    if (indirekt)
    {
        spf_x64_mov_rm32_zext(&j->kod, JIT_C, JIT_D, (g32)offsetof(SPF_vm_jit_routine_t, code_start));
        spf_x64_mov_mr32(&j->kod, JIT_A, JIT_RAHMEN + JIT_RA_FELD(pc), JIT_C);
        // Die Nummer der Routine folgt aus ihrem Platz in der Tabelle
        spf_x64_mov_ri64(&j->kod, JIT_C, (g64)(uintptr_t)jit->routinen);
        spf_x64_neg_r64(&j->kod, JIT_C);
        spf_x64_add_rr_breite(&j->kod, 64, JIT_C, JIT_D);
        spf_x64_shr_r64_imm8(&j->kod, JIT_C, 5);
        spf_x64_mov_mr32(&j->kod, JIT_A, JIT_RAHMEN + JIT_RA_FELD(routine_id), JIT_C);
    }
    else
    {
        spf_x64_mov_mi32(&j->kod, false, JIT_A, JIT_RAHMEN + JIT_RA_FELD(pc), ziel->code_start);
        spf_x64_mov_mi32(&j->kod, false, JIT_A, JIT_RAHMEN + JIT_RA_FELD(routine_id), (g32)b->imm_ganz);
    }
    spf_x64_add_ri32(&j->kod, JIT_A, JIT_RAHMEN);
    spf_x64_mov_mr64(&j->kod, JIT_Z, JIT_Z_FELD(rahmen), JIT_A);
    spf_x64_add_ri32(&j->kod, JIT_R, rahmen_platz);

    if (indirekt)
    {
        spf_x64_jmp_m64(&j->kod, JIT_D, (g32)offsetof(SPF_vm_jit_routine_t, einstieg));
    }
    else if (ziel == &jit->routinen[j->routine->id])
    {
        spf_x64_jmp_marke(&j->kod, j->info[0].marke);
    }
    else if (ziel->code != NULL)
    {
        spf_x64_jmp_stelle(&j->kod, (g64)((n8*)ziel->einstieg - jit->code) - j->basis);
    }
    else
    {
        spf_x64_mov_ri64(&j->kod, JIT_C, (g64)(uintptr_t)&ziel->einstieg);
        spf_x64_jmp_m64(&j->kod, JIT_C, 0);
    }
}

static void
jit_zurückgeben(JIT_t* j, const SPF_vm_befehl_t* b)
{
    // Das Ende des Laufs (oder Callbacks) ist Sache des Interpreters
    spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rahmen));
    spf_x64_cmp_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rahmen_anfang));
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, jit_ausstieg(j, false));
    for (g32 k = 0; k < b->arg_anzahl && k < 16; ++k)
    {
        jit_ablegen(j, jit_argument(j, b, k), JIT_Z, JIT_Z_FELD(rückgabe) + k * 16);
    }
    if (b->arg_anzahl <= 0)
    {
        if (b->a != SPF_IR_WERT_UNGÜLTIG) jit_ablegen(j, b->a, JIT_Z, JIT_Z_FELD(rückgabe));
        else spf_x64_mov_mi32(&j->kod, true, JIT_Z, JIT_Z_FELD(rückgabe), 0);
    }
    spf_x64_mov_rm64(&j->kod, JIT_C, JIT_A, JIT_RA_FELD(sp_vorher));
    spf_x64_mov_mr64(&j->kod, JIT_Z, JIT_Z_FELD(sp), JIT_C);
    spf_x64_sub_ri32(&j->kod, JIT_A, JIT_RAHMEN);
    spf_x64_mov_mr64(&j->kod, JIT_Z, JIT_Z_FELD(rahmen), JIT_A);
    spf_x64_mov_rm64(&j->kod, JIT_A, JIT_A, JIT_RA_FELD(jit_fortsetzung));
    spf_x64_test_rr(&j->kod, JIT_A, JIT_A);
    if (j->rückkehr_marke < 0)
    {
        j->rückkehr_marke = spf_x64_kod_marke_neu(&j->kod);
    }
    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_E, j->rückkehr_marke);
    spf_x64_jmp_r64(&j->kod, JIT_A);
}

static void
jit_logik(JIT_t* j, const SPF_vm_befehl_t* b)
{
    SPF_x64_alu_e op = b->op == SPF_IR_OP_BIT_UND ? SPF_X64_ALU_AND
        : b->op == SPF_IR_OP_BIT_ODER ? SPF_X64_ALU_OR : SPF_X64_ALU_XOR;
    SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
    const JIT_wert_t* wb = jit_wert(j, b->b);
    if (wb != NULL && wb->ort == JIT_ORT_REG && (SPF_x64_reg_e)wb->reg == ziel)
    {
        ziel = JIT_A;
    }
    jit_holen_nach(j, b->a, ziel);
    n64 fest = 0;
    if (jit_konstante(j, b->b, &fest) && jit_passt_32((g64)fest))
    {
        spf_x64_alu_ri32(&j->kod, true, op, ziel, (g32)(g64)fest);
    }
    else
    {
        SPF_x64_reg_e rb = jit_holen(j, b->b, JIT_C);
        if (op == SPF_X64_ALU_AND) spf_x64_and_rr(&j->kod, ziel, rb);
        else if (op == SPF_X64_ALU_OR) spf_x64_or_rr(&j->kod, ziel, rb);
        else spf_x64_xor_rr(&j->kod, ziel, rb);
    }
    jit_fertig(j, b->ziel, ziel);
}

static void
jit_schieben(JIT_t* j, const SPF_vm_befehl_t* b)
{
    w32 links = b->op == SPF_IR_OP_SCHIEBEN_LINKS;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(b->typ);
    SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
    n64 fest = 0;
    if (jit_konstante(j, b->b, &fest))
    {
        n8 um = (n8)(fest & 63);
        jit_holen_nach(j, b->a, ziel);
        if (links) spf_x64_shl_r64_imm8(&j->kod, ziel, um);
        else if (vorzeichenlos) spf_x64_shr_r64_imm8(&j->kod, ziel, um);
        else spf_x64_sar_r64_imm8(&j->kod, ziel, um);
    }
    else
    {
        jit_holen_nach(j, b->b, JIT_C);
        jit_holen_nach(j, b->a, ziel);
        if (links) spf_x64_shl_r64_cl(&j->kod, ziel);
        else if (vorzeichenlos) spf_x64_shr_r64_cl(&j->kod, ziel);
        else spf_x64_sar_r64_cl(&j->kod, ziel);
    }
    if (links && jit_breite(b->typ) < 64)
    {
        jit_kürzen(j, b->typ, ziel, ziel);
    }
    jit_fertig(j, b->ziel, ziel);
}

static void
jit_adresse_index(JIT_t* j, const SPF_vm_befehl_t* b)
{
    SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
    g64 schritt = b->imm_ganz;
    n64 fest = 0;
    if (jit_konstante(j, b->b, &fest) && jit_passt_32((g64)(fest * (n64)schritt)))
    {
        SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
        spf_x64_lea_rm(&j->kod, ziel, ra, (g32)(g64)(fest * (n64)schritt));
        jit_fertig(j, b->ziel, ziel);
        return;
    }
    SPF_x64_reg_e rb = jit_holen(j, b->b, JIT_C);
    g32 skala = 1;
    if (schritt == 2 || schritt == 4 || schritt == 8)
    {
        skala = (g32)schritt;
    }
    else if (schritt != 1)
    {
        if (jit_passt_32(schritt))
        {
            spf_x64_imul_rri32(&j->kod, JIT_C, rb, (g32)schritt);
        }
        else
        {
            spf_x64_mov_rr(&j->kod, JIT_C, rb);
            spf_x64_mov_ri64(&j->kod, JIT_D, schritt);
            spf_x64_imul_rr_breite(&j->kod, 64, JIT_C, JIT_D);
        }
        rb = JIT_C;
    }
    SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
    spf_x64_lea_rmi(&j->kod, ziel, ra, rb, skala, 0);
    jit_fertig(j, b->ziel, ziel);
}

static void
jit_mathe(JIT_t* j, const SPF_vm_befehl_t* b)
{
    if (b->imm_ganz == SPF_MATHE_WURZEL)
    {
        SPF_x64_xmm_e xa = jit_holen_x(j, b->a, JIT_X0);
        spf_x64_sqrtsd(&j->kod, JIT_X0, xa);
    }
    else
    {
        jit_holen_nach(j, b->a, JIT_A);
        spf_x64_shl_r64_imm8(&j->kod, JIT_A, 1);
        spf_x64_shr_r64_imm8(&j->kod, JIT_A, 1);
        spf_x64_movq_xr(&j->kod, JIT_X0, JIT_A);
    }
    jit_d32_runden(j, b->typ, JIT_X0);
    jit_fertig_x(j, b->ziel, JIT_X0);
}

// --- Bündel ---

static SPF_x64_platz_t
jit_bündel_platz(JIT_t* j, g32 v)
{
    const JIT_wert_t* w = jit_wert(j, v);
    SPF_x64_platz_t p = { .bündel = true };
    if (w != NULL)
    {
        p.art = w->ort == JIT_ORT_XMM ? SPF_X64_PLATZ_XMM : SPF_X64_PLATZ_RAHMEN;
        p.reg = w->reg;
        p.zahl = jit_platz(v);
    }
    return p;
}

static void
jit_festdaten(void* wirt, SPF_x64_vek_e op, SPF_x64_xmm_e a, n64 unten, n64 oben, g32 imm)
{
    JIT_t* j = wirt;
    JIT_festdaten_t* f = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&j->festdaten) && f == NULL; ++i)
    {
        JIT_festdaten_t* da = bis_sf_element(&j->festdaten, i);
        f = da->unten == unten && da->oben == oben ? da : NULL;
    }
    if (f == NULL)
    {
        f = bis_sf_anfügen(j->speicher, &j->festdaten);
        *f = (JIT_festdaten_t){ .unten = unten, .oben = oben, .marke = spf_x64_kod_marke_neu(&j->kod) };
    }
    spf_x64_vek_marke(&j->kod, op, (g32)a, f->marke, imm);
}

static g32
jit_bündel_falle(void* wirt, g32 grund)
{
    (void)grund; // den Fehler meldet der Interpreter
    return jit_ausstieg(wirt, false);
}

// Einzelne Zahl für die Bahnen eines Bündels; benutzt RAX und `zwischen`
static SPF_x64_platz_t
jit_bahn_zahl(JIT_t* j, g32 v, SPF_ir_typ_e bahn, SPF_x64_xmm_e zwischen)
{
    if (!spf_ir_typ_ist_dezimal(bahn))
    {
        return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_GPR, .reg = (g32)jit_holen(j, v, JIT_A) };
    }
    SPF_x64_xmm_e x = jit_holen_x(j, v, zwischen);
    if (bahn == SPF_IR_TYP_D32)
    {
        spf_x64_cvtsd2ss(&j->kod, zwischen, x);
        x = zwischen;
    }
    return (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_XMM, .reg = (g32)x };
}

static void
jit_bündel(JIT_t* j, const SPF_vm_befehl_t* b)
{
    SPF_x64_vek_bau_t bau = {
        .kod = &j->kod, .rahmen = JIT_R, .wirt = j, .festdaten = jit_festdaten, .falle = jit_bündel_falle,
    };
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(b->typ);
    const JIT_wert_t* w = jit_wert(j, b->ziel);
    SPF_x64_vek_befehl_t bef = {
        .op = b->op,
        .typ = b->typ,
        .quelle = jit_rechentyp(b),
        .zahl = b->imm_ganz,
        .hoch = b->imm_hoch,
        .a = jit_bündel_platz(j, b->a),
        .b = jit_bündel_platz(j, b->b),
        .ziel = w != NULL && (w->ort == JIT_ORT_XMM || w->ort == JIT_ORT_REG) ? w->reg : -1,
        .prüfen = j->jit->überlauf_prüfung,
    };
    n64 fest = 0;
    switch (b->op)
    {
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            bef.quelle = (SPF_ir_typ_e)b->imm_hoch;
            break;
        case SPF_IR_OP_WANDELN:
            bef.quelle = (SPF_ir_typ_e)b->imm_ganz;
            break;
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            bef.c = jit_bündel_platz(j, jit_argument(j, b, 0));
            break;
        case SPF_IR_OP_BÜNDEL_ALLE:
            bef.a = jit_konstante(j, b->a, &fest)
                ? (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_KONST, .zahl = (g64)fest } : jit_bahn_zahl(j, b->a, bahn, JIT_X0);
            break;
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
            bef.b = jit_bahn_zahl(j, b->b, bahn, JIT_X1);
            break;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            if (jit_konstante(j, b->b, &fest))
            {
                bef.b = (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_KONST, .zahl = (g64)fest };
                break;
            }
            jit_holen_nach(j, b->b, JIT_C);
            bef.b = (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_GPR, .reg = (g32)JIT_C };
            // Das eigene VM-Register ist noch frei
            bef.ablage = (SPF_x64_platz_t){ .art = SPF_X64_PLATZ_RAHMEN, .zahl = jit_platz(b->ziel) };
            break;
        default:
            break;
    }
    if (!spf_ir_typ_ist_bündel(b->typ) && !spf_ir_typ_ist_dezimal(b->typ))
    {
        SPF_x64_reg_e reg = spf_x64_vek_auslesen(&bau, &bef);
        if (!spf_ir_typ_ist_vorzeichenlos(b->typ))
        {
            jit_kürzen(j, b->typ, reg, reg);
        }
        jit_fertig(j, b->ziel, reg);
        return;
    }
    SPF_x64_xmm_e x = spf_x64_vek_ausgeben(&bau, &bef);
    if (b->typ == SPF_IR_TYP_D32)
    {
        spf_x64_cvtss2sd(&j->kod, x, x);
    }
    jit_fertig_x(j, b->ziel, x);
}

// Liefert die Zahl der zusätzlich erledigten Befehle
static g32
jit_befehl(JIT_t* j, const SPF_vm_befehl_t* b)
{
    n64 fest = 0;
    if (b->op == SPF_IR_OP_BÜNDEL_BITS || b->op == SPF_IR_OP_BÜNDEL_BAHN_LESEN ||
        (spf_ir_typ_ist_bündel(jit_rechentyp(b)) && spf_x64_vek_rechnet(b->op)))
    {
        jit_bündel(j, b);
        return 0;
    }
    switch (b->op)
    {
        case SPF_IR_OP_KONST_DEZIMAL:
        {
            d64 wert = b->typ == SPF_IR_TYP_D32 ? (d64)(d32)b->imm_dezimal : b->imm_dezimal;
            n64 bits = 0;
            memcpy(&bits, &wert, sizeof(bits));
            jit_konstante_laden(j, JIT_A, bits);
            jit_fertig(j, b->ziel, JIT_A);
        } break;

        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_NICHTS:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_VTABLE_ADRESSE:
        {
            // Konstanten schreibt nur, wer sie später ohne den Maschinencode braucht
            const JIT_wert_t* w = jit_wert(j, b->ziel);
            if (jit_konstante(j, b->ziel, &fest))
            {
                if (w->durchschreiben)
                {
                    jit_in_speicher(j, b->ziel);
                }
            }
            else if (w != NULL && w->klasse == JIT_KLASSE_BREIT && !spf_ir_typ_ist_bündel(b->typ))
            {
                jit_konstante_speichern(j, JIT_R, jit_platz(b->ziel), (n64)b->imm_ganz, JIT_A);
                jit_konstante_speichern(j, JIT_R, jit_platz(b->ziel) + 8, (n64)b->imm_hoch, JIT_A);
            }
            else
            {
                return -1; // mehrfach beschrieben oder unerwarteter Typ
            }
        } break;

        case SPF_IR_OP_PARAMETER:
            jit_aufnehmen(j, b->ziel, JIT_R, ((g32)b->imm_ganz - j->routine->parameter_anzahl) * 16);
            break;
        case SPF_IR_OP_ERGEBNIS:
            jit_aufnehmen(j, b->ziel, JIT_Z, JIT_Z_FELD(rückgabe) + (g32)b->imm_ganz * 16);
            break;
        case SPF_IR_OP_KOPIE:
            jit_bewegen(j, b->ziel, b->a);
            break;

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
            if (spf_ir_typ_ist_dezimal(b->typ) && b->op >= SPF_IR_OP_ADD_UMBRUCH)
            {
                return -1;
            }
            jit_rechnen(j, b);
            break;
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
            jit_teilen(j, b);
            break;
        case SPF_IR_OP_NEG:
            if (spf_ir_typ_ist_dezimal(b->typ))
            {
                jit_holen_nach(j, b->a, JIT_A);
                spf_x64_mov_ri64(&j->kod, JIT_C, INT64_MIN);
                spf_x64_xor_rr(&j->kod, JIT_A, JIT_C);
                jit_fertig(j, b->ziel, JIT_A);
            }
            else
            {
                SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
                jit_holen_nach(j, b->a, ziel);
                spf_x64_neg_r64(&j->kod, ziel);
                if (jit_breite(b->typ) < 64) jit_kürzen(j, b->typ, ziel, ziel);
                jit_fertig(j, b->ziel, ziel);
            }
            break;

        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            return jit_vergleichen(j, b) ? 1 : 0;

        case SPF_IR_OP_NICHT:
        {
            SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
            spf_x64_test_rr(&j->kod, ra, ra);
            spf_x64_setcc_r8(&j->kod, SPF_X64_BED_E, JIT_A);
            spf_x64_movzx_r64_r8(&j->kod, JIT_A, JIT_A);
            jit_fertig(j, b->ziel, JIT_A);
        } break;
        case SPF_IR_OP_BIT_NICHT:
        {
            SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
            jit_holen_nach(j, b->a, ziel);
            spf_x64_not_r64(&j->kod, ziel);
            if (jit_breite(b->typ) < 64) jit_kürzen(j, b->typ, ziel, ziel);
            jit_fertig(j, b->ziel, ziel);
        } break;
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
            jit_logik(j, b);
            break;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            jit_schieben(j, b);
            break;
        case SPF_IR_OP_WANDELN:
            jit_wandeln(j, b);
            break;

        case SPF_IR_OP_ALLOKA:
            jit_alloka(j, b);
            break;
        case SPF_IR_OP_ADRESSE_VERSATZ:
            if (jit_konstante(j, b->ziel, &fest))
            {
                if (j->werte[b->ziel].durchschreiben)
                {
                    jit_in_speicher(j, b->ziel);
                }
            }
            else
            {
                SPF_x64_reg_e ziel = jit_ziel_reg(j, b->ziel, JIT_A);
                SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
                if (jit_passt_32(b->imm_ganz))
                {
                    spf_x64_lea_rm(&j->kod, ziel, ra, (g32)b->imm_ganz);
                }
                else
                {
                    spf_x64_mov_ri64(&j->kod, JIT_C, b->imm_ganz);
                    spf_x64_lea_rmi(&j->kod, ziel, ra, JIT_C, 1, 0);
                }
                jit_fertig(j, b->ziel, ziel);
            }
            break;
        case SPF_IR_OP_ADRESSE_INDEX:
            jit_adresse_index(j, b);
            break;
        case SPF_IR_OP_LADEN:
            jit_laden(j, b);
            break;
        case SPF_IR_OP_SPEICHERN:
            jit_speichern(j, b);
            break;
        case SPF_IR_OP_NULLEN:
            if (b->imm_ganz > 0)
            {
                jit_nullen(j, jit_stelle(j, b->a, (n64)b->imm_ganz, JIT_A), (n64)b->imm_ganz);
            }
            break;
        case SPF_IR_OP_KOPIEREN:
            jit_kopieren(j, b);
            break;
        case SPF_IR_OP_MATHE:
            jit_mathe(j, b);
            break;
        case SPF_IR_OP_ATOMAR_LADEN:
        case SPF_IR_OP_ATOMAR_SPEICHERN:
        case SPF_IR_OP_ATOMAR_ADDIEREN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN:
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            jit_atomar(j, b);
            break;

        case SPF_IR_OP_UMGEBUNG_LADEN:
            spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rahmen));
            spf_x64_mov_rm64(&j->kod, JIT_A, JIT_A, JIT_RA_FELD(umgebung_adr));
            jit_fertig(j, b->ziel, JIT_A);
            break;
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        {
            SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_C);
            spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rahmen));
            spf_x64_mov_mr64(&j->kod, JIT_A, JIT_RA_FELD(umgebung_adr), ra);
        } break;
        case SPF_IR_OP_UMGEBUNG_MERKEN:
            break;

        case SPF_IR_OP_SPRUNG:
            jit_sprung(j, b->a);
            break;
        case SPF_IR_OP_VERZWEIGUNG:
        {
            SPF_x64_reg_e ra = jit_holen(j, b->a, JIT_A);
            spf_x64_test_rr(&j->kod, ra, ra);
            jit_verzweigen(j, SPF_X64_BED_NE, b);
        } break;
        case SPF_IR_OP_RÜCKGABE:
            jit_zurückgeben(j, b);
            break;
        default:
            return -1;
    }
    return 0;
}

// Erster Befehl nach `p`, der nicht mehr zur Zählstrecke gehört: Der Maschinencode zieht die Schritte einer
// ganzen Strecke am Anfang ab
static g32
jit_strecke(const JIT_t* j, g32 p)
{
    while (p < j->n && j->info[p].art != JIT_ART_AUSSTIEG)
    {
        w32 letzter = j->info[p].art == JIT_ART_AUFRUF || spf_ir_op_ist_terminator(j->bef[p]->op);
        p += j->info[p].art == JIT_ART_PARALLEL ? 2 * j->info[p].länge : 1;
        if (letzter || (p < j->n && j->info[p].block_anfang))
        {
            break;
        }
    }
    return p;
}

// Wo der Maschinencode mit Profil nachsieht, ob Zeit zu buchen ist: Alles seit dem letzten Mal gehört noch der
// Routine, aus der der Befehl vor `p` stammt
static w32
jit_abtasten(const JIT_t* j, const JIT_block_t* block, g32 p)
{
    if (!j->jit->mit_profil)
    {
        return false;
    }
    if (j->info[p].art == JIT_ART_AUFRUF || spf_ir_op_ist_terminator(j->bef[p]->op) ||
        (p < block->ende && jit_ist_vergleich(j->bef[p]->op) && spf_ir_op_ist_terminator(j->bef[p + 1]->op)))
    {
        return true;
    }
    n64 pc = (n64)(j->routine->code_start + p);
    return p > block->anfang &&
        bis_sf_wert(&j->prog->herkunft, pc) != bis_sf_wert(&j->prog->herkunft, pc - 1);
}

static w32
jit_ausgeben(JIT_t* j)
{
    SPF_vm_jit_t* jit = j->jit;
    w32 erreichbar = true;
    n32 schleife_von = 0; // Anfang der innersten Schleife, deren Blöcke gerade an der Reihe sind
    j->rückkehr_marke = -1;
    for (g32 p = 0; p < j->n; ++p)
    {
        j->eintritt_marken[p] = -1;
        if (j->info[p].block_anfang)
        {
            j->info[p].marke = spf_x64_kod_marke_neu(&j->kod);
        }
    }

    for (g32 i = 0; i < j->block_anzahl; ++i)
    {
        g32 nummer = j->reihenfolge[i];
        const JIT_block_t* block = &j->blöcke[nummer];
        j->danach = i + 1 < j->block_anzahl ? j->blöcke[j->reihenfolge[i + 1]].anfang : j->n;
        if (i > 0 && nummer < j->reihenfolge[i - 1])
        {
            j->nächster = 0; // zurück in den Befehlen: die Liste der lebenden Werte neu aufbauen
            j->aktiv_anzahl = 0;
        }
        for (g32 p = block->anfang; p <= block->ende; ++p)
        {
            JIT_befehl_t* info = &j->info[p];
            const SPF_vm_befehl_t* b = j->bef[p];
            if (info->art == JIT_ART_TEIL)
            {
                continue;
            }
            j->pc = p;
            jit_aktiv_nachführen(j, p);
            w32 neue_strecke = false;

            if (info->eintritt)
            {
                const SPF_vm_befehl_t* vorher = j->bef[p - 1];
                if (j->info[p - 1].art == JIT_ART_AUFRUF && j->eintritt_marken[p] >= 0)
                {
                    // Rückkehr aus Maschinencode: Der Interpreter hätte das Ergebnis schon ins VM-Register gelegt
                    spf_x64_kod_marke_setzen(&j->kod, j->eintritt_marken[p]);
                    spf_x64_sub_ri32(&j->kod, JIT_R, (j->routine->register_anzahl + vorher->arg_anzahl) * 16);
                    const JIT_wert_t* w = jit_wert(j, vorher->ziel);
                    if (w != NULL && w->ort != JIT_ORT_KEINER)
                    {
                        if (w->klasse >= JIT_KLASSE_BÜNDEL)
                        {
                            spf_x64_movups_xm(&j->kod, JIT_X0, JIT_Z, JIT_Z_FELD(rückgabe));
                            spf_x64_movups_mx(&j->kod, JIT_R, jit_platz(vorher->ziel), JIT_X0);
                        }
                        else
                        {
                            spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rückgabe));
                            spf_x64_mov_mr64(&j->kod, JIT_R, jit_platz(vorher->ziel), JIT_A);
                        }
                    }
                }
                j->eintritt_marken[p] = spf_x64_kod_marke_neu(&j->kod);
                spf_x64_kod_marke_setzen(&j->kod, j->eintritt_marken[p]);
                for (g32 k = 0; k < j->aktiv_anzahl; ++k)
                {
                    jit_in_register(j, j->aktiv[k]);
                }
                erreichbar = true;
                neue_strecke = true;
            }
            if (info->block_anfang)
            {
                spf_x64_kod_marke_setzen(&j->kod, info->marke);
                erreichbar = true;
                neue_strecke = true;
            }
            if (p == block->anfang && block->schleife == nummer)
            {
                schleife_von = spf_x64_kod_position(&j->kod);
            }
            if (info->schleifen_kopf && !info->eintritt)
            {
                JIT_kopf_t* kopf = bis_sf_anfügen(j->speicher, &j->köpfe);
                kopf->pc = p;
                kopf->anzahl = jit_aktive_sammeln(j, true, &kopf->werte);
            }
            if (!erreichbar)
            {
                continue;
            }
            if (neue_strecke)
            {
                j->letzter_ausstieg = NULL;
                j->strecke_ende = jit_strecke(j, p);
                if (j->strecke_ende > p)
                {
                    spf_x64_sub_ri32(&j->kod, JIT_N, j->strecke_ende - p);
                    spf_x64_jcc_marke(&j->kod, SPF_X64_BED_B, jit_ausstieg(j, false));
                }
            }

            if (jit_abtasten(j, block, p))
            {
                spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(profil_offen));
                spf_x64_mov_rm64(&j->kod, JIT_A, JIT_A, 0);
                spf_x64_test_rr(&j->kod, JIT_A, JIT_A);
                spf_x64_jcc_marke(&j->kod, SPF_X64_BED_NE, jit_ausstieg(j, false));
            }

            switch ((JIT_art_e)info->art)
            {
                case JIT_ART_AUSSTIEG:
                    spf_x64_jmp_marke(&j->kod, jit_ausstieg(j, false));
                    erreichbar = false;
                    break;
                case JIT_ART_AUFRUF:
                    jit_aufrufen(j, b);
                    erreichbar = false;
                    break;
                case JIT_ART_HILFE:
                    jit_hilfe_rufen(j, b);
                    break;
                case JIT_ART_PARALLEL:
                    jit_parallel(j, p);
                    break;
                default:
                {
                    g32 zusätzlich = jit_befehl(j, b);
                    if (zusätzlich < 0)
                    {
                        return false;
                    }
                    p += zusätzlich;
                    erreichbar = !spf_ir_op_ist_terminator(j->bef[p]->op);
                } break;
            }
        }
        if (erreichbar && !spf_ir_op_ist_terminator(j->bef[block->ende]->op) && j->danach != block->ende + 1)
        {
            spf_x64_jmp_marke(&j->kod, j->info[block->ende + 1].marke);
        }
        if (block->schleife >= 0 &&
            (i + 1 == j->block_anzahl || j->blöcke[j->reihenfolge[i + 1]].schleife != block->schleife))
        {
            spf_x64_kod_schleife_ausrichten(&j->kod, schleife_von, spf_x64_kod_position(&j->kod));
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&j->ausstiege); ++i)
    {
        const JIT_ausstieg_t* a = bis_sf_element(&j->ausstiege, i);
        spf_x64_kod_marke_setzen(&j->kod, a->marke);
        for (g32 k = 0; k < a->anzahl; ++k)
        {
            jit_in_speicher(j, a->werte[k]);
        }
        spf_x64_add_ri32(&j->kod, JIT_N, (g32)a->zurück);
        spf_x64_mov_rm64(&j->kod, JIT_A, JIT_Z, JIT_Z_FELD(rahmen));
        spf_x64_mov_mi32(&j->kod, false, JIT_A, JIT_RA_FELD(pc), j->routine->code_start + a->pc);
        spf_x64_jmp_stelle(&j->kod, jit->ausstieg_befehl - j->basis);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&j->köpfe); ++i)
    {
        const JIT_kopf_t* kopf = bis_sf_element(&j->köpfe, i);
        j->eintritt_marken[kopf->pc] = spf_x64_kod_marke_neu(&j->kod);
        spf_x64_kod_marke_setzen(&j->kod, j->eintritt_marken[kopf->pc]);
        for (g32 k = 0; k < kopf->anzahl; ++k)
        {
            jit_in_register(j, kopf->werte[k]);
        }
        spf_x64_jmp_marke(&j->kod, j->info[kopf->pc].marke);
    }
    if (j->eintritt_marken[0] < 0)
    {
        j->eintritt_marken[0] = j->info[0].marke;
    }
    if (j->rückkehr_marke >= 0)
    {
        spf_x64_kod_marke_setzen(&j->kod, j->rückkehr_marke);
        spf_x64_jmp_stelle(&j->kod, jit->ausstieg_rückkehr - j->basis);
    }
    // Nur wegen der Schleifen: Kürzere Sprünge allein bringen hier nichts, die meisten führen weit weg zu Ausstiegen
    if (bis_sf_anzahl(&j->kod.ausrichtungen) > 0)
    {
        spf_x64_kod_sprünge_kürzen(&j->kod);
    }
    // Erst jetzt steht fest, wo der Code endet; die Festdaten müssen auf 16 Byte liegen
    for (n64 i = 0; i < bis_sf_anzahl(&j->festdaten); ++i)
    {
        const JIT_festdaten_t* f = bis_sf_element(&j->festdaten, i);
        spf_x64_kod_festdaten(&j->kod, f->unten, f->oben, f->marke);
    }
    return spf_x64_kod_marken_auflösen(&j->kod);
}

static g64
jit_ablegen_code(SPF_vm_jit_t* jit, BIS_speicher_t* speicher, SPF_x64_kodierer_t* kod)
{
    g64 größe = (g64)spf_x64_kod_position(kod);
    g64 versatz = jit->code_benutzt;
    if (größe <= 0 || versatz + größe > JIT_CODE_BEREICH)
    {
        return -1;
    }
    n8* flach = speicher->Anfordern(speicher, größe);
    for (g64 i = 0; i < größe; ++i)
    {
        flach[i] = bis_sf_wert(&kod->bytes, i);
    }
    if (!bis_bs_code_bereich_schreiben(jit->code, versatz, flach, größe))
    {
        return -1;
    }
    // Der Kodierer richtet Schleifen nach dem Anfang der Routine aus, darum beginnt sie auf einer Cachezeile.
    // Mit Fäden bekommt jede Übersetzung eigene Seiten: Auf angefangenen läuft vielleicht gerade jemand
    jit->code_benutzt = (g64)vm_ausrichten((n64)(versatz + größe), jit->mit_fäden ? 4096 : SPF_X64_CACHEZEILE);
    return versatz;
}

static w32
jit_übersetzen(SPF_vm_jit_t* jit, g32 id)
{
    JIT_t j = { .jit = jit, .speicher = &jit->arbeit, .prog = jit->prog };
    j.routine = bis_sf_element(&jit->prog->routinen, (n64)id);
    j.n = j.routine->code_anzahl;
    if (j.n <= 0 || j.n > JIT_MAX_BEFEHLE || j.routine->ir == NULL)
    {
        return false;
    }
    j.ir = j.routine->ir;
    j.ir_werte = j.ir->nächste_wert_id;
    j.wert_anzahl = j.routine->register_anzahl;
    j.basis = jit->code_benutzt;
    bis_sf_init(&j.ausstiege);
    bis_sf_init(&j.köpfe);
    bis_sf_init(&j.festdaten);
    spf_x64_kodierer_init(j.speicher, &j.kod);
    j.kod.ausrichten_höchstens = JIT_AUSRICHTEN;
    j.bef = jit_anfordern(&j, (n64)j.n * sizeof(SPF_vm_befehl_t*));
    j.info = jit_anfordern(&j, ((n64)j.n + 1) * sizeof(JIT_befehl_t));
    j.werte = jit_anfordern(&j, (n64)j.wert_anzahl * sizeof(JIT_wert_t));
    j.eintritt_marken = jit_anfordern(&j, ((n64)j.n + 1) * sizeof(g32));
    for (g32 p = 0; p < j.n; ++p)
    {
        j.bef[p] = bis_sf_element(&jit->prog->befehle, (n64)(j.routine->code_start + p));
    }
    // Der letzte Befehl muss ein Sprung sein, sonst liefe der Maschinencode hinaus
    if (!spf_ir_op_ist_terminator(j.bef[j.n - 1]->op))
    {
        return false;
    }

    jit_zerlegen(&j);
    jit_reihen(&j);
    jit_lebenszeiten(&j);
    jit_konstanten(&j);
    jit_register_verteilen(&j);
    if (!jit_ausgeben(&j))
    {
        return false;
    }
    g64 versatz = jit_ablegen_code(jit, j.speicher, &j.kod);
    if (versatz < 0)
    {
        return false;
    }

    SPF_vm_jit_code_t* code = jit->dauer.Anfordern(
        &jit->dauer, (g64)(sizeof(SPF_vm_jit_code_t) + (n64)j.n * sizeof(n32)));
    code->parameter_ende = -1;
    for (g32 p = 0; p < j.n; ++p)
    {
        g32 marke = j.eintritt_marken[p];
        code->eintritte[p] = marke >= 0 ? (n32)(versatz + bis_sf_wert(&j.kod.marken_versätze, (n64)marke)) : 0;
        if (j.bef[p]->op == SPF_IR_OP_PARAMETER)
        {
            code->parameter_ende = p;
        }
    }
    SPF_vm_jit_routine_t* r = &jit->routinen[id];
    n8* einstieg = jit->code + versatz + bis_sf_wert(&j.kod.marken_versätze, (n64)j.info[0].marke);
    __atomic_store_n(&r->code, code, __ATOMIC_RELEASE);
    __atomic_store_n(&r->einstieg, (void*)einstieg, __ATOMIC_RELEASE);
    jit->anzahl += 1;
    return true;
}

// --- Schnittstelle zum Interpreter ---------------------------------------------------------------

static void
jit_ausstieg_ausgeben(SPF_x64_kodierer_t* kod, SPF_vm_jit_grund_e grund, w32 win)
{
    spf_x64_mov_mr64(kod, JIT_Z, JIT_Z_FELD(rest), JIT_N);
    if (win)
    {
        for (g32 i = 0; i < 10; ++i)
        {
            spf_x64_movups_xm(kod, (SPF_x64_xmm_e)(SPF_X64_XMM6 + i), SPF_X64_RSP, 32 + 16 * i);
        }
    }
    spf_x64_mov_ri64(kod, SPF_X64_RAX, (g64)grund);
    spf_x64_add_ri32(kod, SPF_X64_RSP, 200);
    static const SPF_x64_reg_e reihe[] = {
        SPF_X64_R15, SPF_X64_R14, SPF_X64_R13, SPF_X64_R12, SPF_X64_RDI, SPF_X64_RSI, SPF_X64_RBP, SPF_X64_RBX,
    };
    for (g32 i = 0; i < 8; ++i)
    {
        spf_x64_pop(kod, reihe[i]);
    }
    spf_x64_ret(kod);
}

// Legt beim ersten Bedarf den Codebereich, die Routinentabelle, den Eintritt und die drei Ausstiege an
static w32
jit_bereitmachen(SPF_vm_jit_t* jit)
{
    // Abstände im VM-Speicher müssen als 32-Bit-Konstante in einen Befehl passen
    if (jit->mem_größe >= 0x7FFF0000ULL)
    {
        return false;
    }
    jit->code = bis_bs_code_bereich_anlegen(JIT_CODE_BEREICH);
    if (jit->code == NULL)
    {
        return false;
    }
    jit->arbeit = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    jit->dauer = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;
    SPF_x64_kodierer_t kod;
    spf_x64_kodierer_init(&jit->arbeit, &kod);
    static const SPF_x64_reg_e reihe[] = {
        SPF_X64_RBX, SPF_X64_RBP, SPF_X64_RSI, SPF_X64_RDI, SPF_X64_R12, SPF_X64_R13, SPF_X64_R14, SPF_X64_R15,
    };
    for (g32 i = 0; i < 8; ++i)
    {
        spf_x64_push(&kod, reihe[i]);
    }
    // 32 Byte Schattenplatz für C-Aufrufe, 160 für XMM6 bis XMM15, 8 zum Ausrichten
    spf_x64_sub_ri32(&kod, SPF_X64_RSP, 200);
    if (win)
    {
        for (g32 i = 0; i < 10; ++i)
        {
            spf_x64_movups_mx(&kod, SPF_X64_RSP, 32 + 16 * i, (SPF_x64_xmm_e)(SPF_X64_XMM6 + i));
        }
    }
    spf_x64_mov_rr(&kod, SPF_X64_RAX, win ? SPF_X64_RDX : SPF_X64_RSI);
    spf_x64_mov_rr(&kod, JIT_Z, win ? SPF_X64_RCX : SPF_X64_RDI);
    spf_x64_mov_rm64(&kod, JIT_R, JIT_Z, JIT_Z_FELD(regs));
    spf_x64_mov_rm64(&kod, JIT_N, JIT_Z, JIT_Z_FELD(rest));
    spf_x64_mov_ri64(&kod, JIT_MEM, (g64)(uintptr_t)jit->mem + 1);
    spf_x64_jmp_r64(&kod, SPF_X64_RAX);

    jit->ausstieg_befehl = (g64)spf_x64_kod_position(&kod);
    jit_ausstieg_ausgeben(&kod, SPF_VM_JIT_BEFEHL, win);
    jit->ausstieg_aufruf = (g64)spf_x64_kod_position(&kod);
    jit_ausstieg_ausgeben(&kod, SPF_VM_JIT_AUFRUF, win);
    jit->ausstieg_rückkehr = (g64)spf_x64_kod_position(&kod);
    jit_ausstieg_ausgeben(&kod, SPF_VM_JIT_RÜCKKEHR, win);
    if (jit_ablegen_code(jit, &jit->arbeit, &kod) != 0)
    {
        return false;
    }
    void* betreten = jit->code;
    memcpy(&jit->betreten, &betreten, sizeof(betreten));

    n64 anzahl = bis_sf_anzahl(&jit->prog->routinen);
    jit->routinen = jit->dauer.Anfordern(&jit->dauer, (g64)(anzahl * sizeof(SPF_vm_jit_routine_t)));
    for (n64 i = 0; i < anzahl; ++i)
    {
        const SPF_vm_routine_t* r = bis_sf_element(&jit->prog->routinen, i);
        jit->routinen[i] = (SPF_vm_jit_routine_t){
            .einstieg = jit->code + jit->ausstieg_aufruf,
            .code_start = r->code_start,
            .register_anzahl = r->register_anzahl,
            .parameter_anzahl = r->ist_fremd ? -1 : r->parameter_anzahl,
        };
    }
    jit->arbeit.Zurücksetzen(&jit->arbeit);
    return true;
}

// SSE3, SSSE3, SSE4.1, SSE4.2 und POPCNT, zusammen x86-64-v2 (wie sss_rt_prozessor_pruefen in rt/sss_rt.c)
static w32
jit_kann_sse42(void)
{
    const unsigned nötig = 1U << 0 | 1U << 9 | 1U << 19 | 1U << 20 | 1U << 23;
    unsigned a = 0, b = 0, c = 0, d = 0;
    return __get_cpuid(1, &a, &b, &c, &d) && (c & nötig) == nötig;
}

static void
vm_jit_init(SPF_vm_jit_t* jit, SPF_vm_programm_t* prog, n8* mem, n64 mem_größe, const SPF_backend_optionen_t* opt, w32 mit_fäden)
{
    memset(jit, 0, sizeof(*jit));
    jit->prog = prog;
    jit->mem = mem;
    jit->mem_größe = mem_größe;
    jit->ohne_grenze = opt->fremd != NULL;
    jit->überlauf_prüfung = prog->sicherheits_modus == SPF_SICHERHEIT_DEBUG ||
        prog->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER;
    jit->mit_fäden = mit_fäden;
    jit->mit_sse42 = !opt->jit_ohne_sse42 && jit_kann_sse42();
    jit->mit_profil = opt->profil != NULL;
    jit->schwelle = opt->jit_schwelle > 0 ? opt->jit_schwelle : JIT_SCHWELLE;
    jit->vorlauf = opt->jit_schwelle > 0 ? 0 : JIT_VORLAUF;
    if (mit_fäden)
    {
        bis_bs_sperre_init(&jit->sperre);
        jit->hat_sperre = true;
    }
}

static void
vm_jit_freigeben(SPF_vm_jit_t* jit)
{
    if (jit == NULL)
    {
        return;
    }
    if (jit->code != NULL)
    {
        bis_bs_code_bereich_freigeben(jit->code, JIT_CODE_BEREICH);
        bis_speicher_arena_zerstören(&jit->arbeit);
        bis_speicher_arena_zerstören(&jit->dauer);
        jit->code = NULL;
    }
    if (jit->hat_sperre)
    {
        bis_bs_sperre_zerstören(&jit->sperre);
        jit->hat_sperre = false;
    }
    jit->stand = -1;
}

static n64
vm_jit_anzahl(const SPF_vm_jit_t* jit)
{
    return jit != NULL ? jit->anzahl : 0;
}

static void
jit_sperren(SPF_vm_jit_t* jit)
{
    if (jit->hat_sperre) bis_bs_sperre_sperren(&jit->sperre);
}

static void
jit_entsperren(SPF_vm_jit_t* jit)
{
    if (jit->hat_sperre) bis_bs_sperre_entsperren(&jit->sperre);
}

// Maschinencode, der an der Stelle `rahmen->pc` weitermachen kann, sonst NULL. Zählt dabei, wie oft die Routine
// hier vorbeikommt, und übersetzt sie, wenn sie warm genug ist. `übersetzt`: Für sie gibt es Maschinencode.
static void*
vm_jit_eintritt(SPF_vm_jit_t* jit, const SPF_vm_rahmen_t* rahmen, w32* übersetzt)
{
    *übersetzt = false;
    g32 stand = __atomic_load_n(&jit->stand, __ATOMIC_ACQUIRE);
    if (stand <= 0)
    {
        if (stand < 0 || __atomic_sub_fetch(&jit->vorlauf, 1, __ATOMIC_RELAXED) > 0)
        {
            return NULL;
        }
        jit_sperren(jit);
        if (jit->stand == 0)
        {
            __atomic_store_n(&jit->stand, jit_bereitmachen(jit) ? 1 : -1, __ATOMIC_RELEASE);
        }
        stand = jit->stand;
        jit_entsperren(jit);
        if (stand < 0)
        {
            return NULL;
        }
    }

    SPF_vm_jit_routine_t* r = &jit->routinen[rahmen->routine_id];
    SPF_vm_jit_code_t* code = __atomic_load_n(&r->code, __ATOMIC_ACQUIRE);
    if (code == NULL)
    {
        g32 wärme = __atomic_load_n(&r->wärme, __ATOMIC_RELAXED);
        if (wärme < 0)
        {
            return NULL;
        }
        if (wärme + 1 < jit->schwelle)
        {
            __atomic_store_n(&r->wärme, wärme + 1, __ATOMIC_RELAXED);
            return NULL;
        }
        jit_sperren(jit);
        if (r->code == NULL && r->wärme >= 0)
        {
            if (!jit_übersetzen(jit, rahmen->routine_id))
            {
                __atomic_store_n(&r->wärme, -1, __ATOMIC_RELAXED);
            }
            jit->arbeit.Zurücksetzen(&jit->arbeit);
        }
        code = r->code;
        jit_entsperren(jit);
        if (code == NULL)
        {
            return NULL;
        }
    }

    *übersetzt = true;
    g32 p = rahmen->pc - r->code_start;
    // Der Maschinencode kennt nur die deklarierte Parameterzahl; der Eintritt ins Programm übergibt keine
    if (code->eintritte[p] == 0 || (rahmen->param_anzahl != r->parameter_anzahl && p <= code->parameter_ende))
    {
        return NULL;
    }
    return jit->code + code->eintritte[p];
}

// Der Sanitizer sucht vor dem Ziel eines Funktionszeigers eine Kennung; erzeugter Code hat keine
#if defined(__clang__)
__attribute__((no_sanitize("function")))
#endif
static SPF_vm_jit_grund_e
vm_jit_laufen(SPF_vm_jit_t* jit, SPF_vm_jit_zustand_t* zustand, void* code)
{
    return (SPF_vm_jit_grund_e)jit->betreten(zustand, code);
}

#endif
