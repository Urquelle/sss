#include "spf/vm.h"
#include "spf/lexer.h"
#include "spf/asb_kinder.h"
#include "spf/erweiterung.h"
#include "spf/schöpfer.h"
#include "spf/syntax.h"
#include "spf/vm_fremd.h"
#include "spf/zeichen.h"
#include "spf/x64_kodierer.h"
#include "spf/x64_vektor.h"
#include "rt/sss_128.h"
#include "bis/bs.h"

#include <math.h>
#include <stddef.h>
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define SPF_VM_STANDARD_MAX_SCHRITTE   10000000ULL
#define SPF_VM_STANDARD_SPEICHER_GRÖSSE (16ULL * 1024ULL * 1024ULL) // wie nativ, SSS_RT_ARENA_GRÖSSE in q/rt/sss_rt.c
#define SPF_VM_MAX_AUFRUF_TIEFE        1024
#define SPF_VM_ROUTINENWERT            (1ULL << 62)
#define SPF_VM_AUSRICHTUNG             4096ULL
#define SPF_VM_OHNE_GRENZE             0ULL
#define SPF_VM_NULLSEITE               4096ULL
#define SPF_VM_REGISTER_STAPEL_GRÖSSE  65536
#define SPF_VM_NACHREICHEN_GRÖSSE      (1024ULL * 1024ULL) // Platz für `spf_vm_nachreichen`, nur beim Inspizieren

typedef struct SPF_vm_jit_t SPF_vm_jit_t;
typedef struct SPF_vm_profil_faden_t SPF_vm_profil_faden_t;

typedef union SPF_vm_wert_t SPF_vm_wert_t;
union SPF_vm_wert_t
{
    g64 g;
    n64 n;
    d64 d;
    sss_u128 q; // 128-Bit-Ganzzahlen; q.lo deckt sich mit g und n
    SPF_ir_bündel_t b;
};

typedef struct SPF_vm_rahmen_t SPF_vm_rahmen_t;
struct SPF_vm_rahmen_t
{
    g32 routine_id;
    g32 pc;
    g32 rückgabe_reg;
    g32 reg_basis;
    g32 param_basis;
    g32 param_anzahl;
    n64 sp_vorher;
    n64 umgebung_adr;
    n64 jit_fortsetzung; // wohin der Maschinencode nach dem laufenden Aufruf zurückspringt; 0: zum Interpreter
};

// Ein Eintritt in den Interpreter, für den Inspektor. Ein Callback beginnt eine neue Ebene über der des Aufrufers
typedef struct SPF_vm_ebene_t SPF_vm_ebene_t;
struct SPF_vm_ebene_t
{
    SPF_vm_ebene_t* darunter;
    SPF_vm_ebene_t* unterste; // desselben Fadens
    // Nur in der untersten; führt, wer zusieht
    SPF_vm_ebene_t* oberste;
    SPF_vm_ebene_t* davor;
    SPF_vm_ebene_t* danach;
    g32 rahmen_darunter; // so viele Rahmen haben die Ebenen darunter
    g32 tiefe;           // oberster Rahmen in `rahmen_stapel`
    n64 faden;           // `thread_index`, 0: Hauptfaden
    w32 ist_faser;
    const SPF_vm_programm_t* prog;
    const n8* mem;
    const SPF_vm_wert_t* reg_stapel;
    const SPF_vm_rahmen_t* rahmen_stapel;
    const struct vm_rückruf_kontext_t* kontext; // womit der Interpreter hier betreten wurde, für `spf_vm_ebene_rufen`
};

typedef struct SPF_vm_lauf_t SPF_vm_lauf_t;
typedef struct SPF_vm_faden_t SPF_vm_faden_t;
typedef struct SPF_vm_bereiche_t SPF_vm_bereiche_t;

// Womit der Interpreter hinter dem Stand eines Aufrufers erneut betreten wird
typedef struct vm_rückruf_kontext_t vm_rückruf_kontext_t;
struct vm_rückruf_kontext_t
{
    BIS_speicher_t* speicher;
    SPF_vm_programm_t* prog;
    n8* mem;
    n64 mem_größe;
    n64* sp_zgr;
    SPF_vm_wert_t* reg_stapel;      // erster freier Platz
    SPF_vm_rahmen_t* rahmen_stapel; // erster freier Rahmen
    g32 reg_kapazität;              // freie Plätze ab reg_stapel
    g32 rahmen_kapazität;           // freie Rahmen ab rahmen_stapel
    n64 max_schritte;
    n64* schritte_zgr;
    SPF_backend_optionen_t* opt;
    SPF_vm_faden_t* faden;
    SPF_vm_bereiche_t* bereiche;
    n64 umgebung_adr;
    vm_rückruf_kontext_t* vorheriger;
};

static w32
vm_ganzzahl_rechnen(
    SPF_ir_op_e op,
    SPF_ir_typ_e typ,
    SPF_vm_wert_t a,
    SPF_vm_wert_t b,
    w32 prüfe_überlauf,
    SPF_vm_wert_t* erg)
{
    w32 ist_add = (op == SPF_IR_OP_ADD || op == SPF_IR_OP_ADD_UMBRUCH);
    w32 ist_sub = (op == SPF_IR_OP_SUB || op == SPF_IR_OP_SUB_UMBRUCH);
    w32 ov = false;

    switch (typ)
    {
        case SPF_IR_TYP_G8:
        {
            g8 va = (g8)a.g, vb = (g8)b.g, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->g = (g64)vr;
            return true;
        }
        case SPF_IR_TYP_G16:
        {
            g16 va = (g16)a.g, vb = (g16)b.g, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->g = (g64)vr;
            return true;
        }
        case SPF_IR_TYP_G32:
        {
            g32 va = (g32)a.g, vb = (g32)b.g, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->g = (g64)vr;
            return true;
        }
        case SPF_IR_TYP_G64:
        {
            g64 va = a.g, vb = b.g, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->g = vr;
            return true;
        }
        case SPF_IR_TYP_N8:
        {
            n8 va = (n8)a.n, vb = (n8)b.n, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->n = (n64)vr;
            return true;
        }
        case SPF_IR_TYP_N16:
        {
            n16 va = (n16)a.n, vb = (n16)b.n, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->n = (n64)vr;
            return true;
        }
        case SPF_IR_TYP_N32:
        {
            n32 va = (n32)a.n, vb = (n32)b.n, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->n = (n64)vr;
            return true;
        }
        case SPF_IR_TYP_N64:
        {
            n64 va = a.n, vb = b.n, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (prüfe_überlauf && ov) return false;
            erg->n = vr;
            return true;
        }
        default:
        {
            n64 vr = ist_add ? (a.n + b.n) : (ist_sub ? (a.n - b.n) : (a.n * b.n));
            erg->n = vr;
            return true;
        }
    }
}

// Rechenbefehle auf 128-Bit-Ganzzahlen; false: der Befehl ist breitenunabhängig
static w32
vm_128_ausführen(
    SPF_ir_op_e op,
    SPF_ir_typ_e typ,
    SPF_vm_wert_t* regs,
    g32 ziel,
    g32 a,
    g32 b,
    w32 prüfe_überlauf,
    const char** fehler)
{
    w32 vorzeichen = typ == SPF_IR_TYP_G128;
    int rechnen = -1;
    w32 prüfen = false;

    switch (op)
    {
        case SPF_IR_OP_ADD:              rechnen = SSS_128_ADD; prüfen = prüfe_überlauf; break;
        case SPF_IR_OP_SUB:              rechnen = SSS_128_SUB; prüfen = prüfe_überlauf; break;
        case SPF_IR_OP_MUL:              rechnen = SSS_128_MUL; prüfen = prüfe_überlauf; break;
        case SPF_IR_OP_ADD_UMBRUCH:      rechnen = SSS_128_ADD; break;
        case SPF_IR_OP_SUB_UMBRUCH:      rechnen = SSS_128_SUB; break;
        case SPF_IR_OP_MUL_UMBRUCH:      rechnen = SSS_128_MUL; break;
        case SPF_IR_OP_DIV:              rechnen = SSS_128_DIV; break;
        case SPF_IR_OP_MOD:              rechnen = SSS_128_MOD; break;
        case SPF_IR_OP_SCHIEBEN_LINKS:   rechnen = SSS_128_SCHIEBEN_LINKS; break;
        case SPF_IR_OP_SCHIEBEN_RECHTS:  rechnen = SSS_128_SCHIEBEN_RECHTS; break;
        case SPF_IR_OP_NEG:              regs[ziel].q = sss_128_neg(regs[a].q); return true;
        case SPF_IR_OP_BIT_NICHT:        regs[ziel].q = sss_128_neu(~regs[a].q.lo, ~regs[a].q.hi); return true;
        case SPF_IR_OP_BIT_UND:          regs[ziel].q = sss_128_neu(regs[a].q.lo & regs[b].q.lo, regs[a].q.hi & regs[b].q.hi); return true;
        case SPF_IR_OP_BIT_ODER:         regs[ziel].q = sss_128_neu(regs[a].q.lo | regs[b].q.lo, regs[a].q.hi | regs[b].q.hi); return true;
        case SPF_IR_OP_BIT_XOR:          regs[ziel].q = sss_128_neu(regs[a].q.lo ^ regs[b].q.lo, regs[a].q.hi ^ regs[b].q.hi); return true;
        case SPF_IR_OP_GLEICH:           regs[ziel].g = sss_128_gleich(regs[a].q, regs[b].q); return true;
        case SPF_IR_OP_UNGLEICH:         regs[ziel].g = !sss_128_gleich(regs[a].q, regs[b].q); return true;
        case SPF_IR_OP_KLEINER:          regs[ziel].g = sss_128_vergleich(regs[a].q, regs[b].q, vorzeichen) < 0; return true;
        case SPF_IR_OP_KLEINER_GLEICH:   regs[ziel].g = sss_128_vergleich(regs[a].q, regs[b].q, vorzeichen) <= 0; return true;
        case SPF_IR_OP_GRÖSSER:          regs[ziel].g = sss_128_vergleich(regs[a].q, regs[b].q, vorzeichen) > 0; return true;
        case SPF_IR_OP_GRÖSSER_GLEICH:   regs[ziel].g = sss_128_vergleich(regs[a].q, regs[b].q, vorzeichen) >= 0; return true;
        default:                         return false;
    }

    sss_u128 erg = { 0, 0 };
    switch (sss_128_rechnen(rechnen, &erg, regs[a].q, regs[b].q, vorzeichen, prüfen))
    {
        case SSS_128_ÜBERLAUF:      *fehler = "VM: Ganzzahl-Überlauf"; return true;
        case SSS_128_DIVISION_NULL: *fehler = "VM: Division durch Null"; return true;
        case SSS_128_MODULO_NULL:   *fehler = "VM: Modulo durch Null"; return true;
        default:                    regs[ziel].q = erg; return true;
    }
}

// Zahl für ein Bündel, dessen Bahnen den Typ `bahn` haben
static void
vm_bahn_setzen(SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i, SPF_vm_wert_t zahl)
{
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        spf_ir_bündel_bahn_dezimal_setzen(b, bahn, i, zahl.d);
        return;
    }
    spf_ir_bündel_bahn_ganz_setzen(b, bahn, i, zahl.g);
}

// Befehle mit einem Bündel als Ergebnis und Vergleiche von Bündeln (`quelle`: Typ der Operanden). false: der Befehl
// rechnet nicht mit Bahnen, sondern bewegt nur den ganzen Wert
static w32
vm_bündel_ausführen(
    const SPF_vm_programm_t* prog,
    const SPF_vm_befehl_t* bef,
    SPF_ir_typ_e quelle,
    SPF_vm_wert_t* regs,
    w32 prüfe_überlauf,
    const char** fehler)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(bef->typ);
    const SPF_ir_bündel_t leer = { .teil = { 0, 0 } };
    const SPF_ir_bündel_t* a = bef->a >= 0 ? &regs[bef->a].b : &leer;
    const SPF_ir_bündel_t* b = bef->b >= 0 ? &regs[bef->b].b : &leer;
    const SPF_ir_bündel_t* c = &leer;
    SPF_ir_bündel_t muster = { .teil = { (n64)bef->imm_ganz, (n64)bef->imm_hoch } };
    g64 zahl = bef->imm_ganz;
    switch (bef->op)
    {
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_SPEICHERN:
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_AUFRUF_INDIREKT:
        case SPF_IR_OP_RÜCKGABE:
        case SPF_IR_OP_ERGEBNIS:
            return false;
        case SPF_IR_OP_KONST_BÜNDEL:
            regs[bef->ziel].b = muster;
            return true;
        case SPF_IR_OP_BÜNDEL_ALLE:
        {
            SPF_ir_bündel_t erg = leer;
            for (g32 i = 0; i < spf_ir_typ_bahnen(bef->typ); ++i)
            {
                vm_bahn_setzen(&erg, bahn, i, regs[bef->a]);
            }
            regs[bef->ziel].b = erg;
            return true;
        }
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        {
            SPF_ir_bündel_t erg = *a;
            vm_bahn_setzen(&erg, bahn, (g32)bef->imm_ganz, regs[bef->b]);
            regs[bef->ziel].b = erg;
            return true;
        }
        case SPF_IR_OP_BÜNDEL_ORDNEN:
            b = &muster;
            break;
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            c = &regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start)].b;
            break;
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            zahl = regs[bef->b].g;
            break;
        case SPF_IR_OP_BÜNDEL_RECHNEN:
            quelle = (SPF_ir_typ_e)bef->imm_hoch;
            break;
        case SPF_IR_OP_WANDELN:
            quelle = (SPF_ir_typ_e)bef->imm_ganz;
            break;
        default:
            break;
    }
    SPF_ir_bündel_t erg;
    w32 gilt = spf_ir_bündel_rechnen(bef->op, bef->typ, quelle, zahl, a, b, c, &erg);
    if (!gilt && bef->op == SPF_IR_OP_DIV)
    {
        *fehler = "VM: Division durch Null";
        return true;
    }
    if (!gilt && prüfe_überlauf)
    {
        *fehler = "VM: Ganzzahl-Überlauf";
        return true;
    }
    regs[bef->ziel].b = erg;
    return true;
}

// Eine Bahn oder die Zusammenfassung einer Maske als einzelne Zahl
static void
vm_bündel_auslesen(const SPF_vm_befehl_t* bef, SPF_vm_wert_t* regs)
{
    SPF_ir_bündel_t b = regs[bef->a].b;
    SPF_vm_wert_t erg = { .q = { 0, 0 } };
    if (bef->op == SPF_IR_OP_BÜNDEL_BITS)
    {
        erg.n = spf_ir_bündel_bits_auswerten(&b, (SPF_ir_typ_e)bef->imm_hoch, bef->imm_ganz);
    }
    else if (spf_ir_typ_ist_dezimal(bef->typ))
    {
        erg.d = spf_ir_bündel_bahn_dezimal(&b, bef->typ, (g32)bef->imm_ganz);
    }
    else
    {
        erg.g = spf_ir_bündel_bahn_ganz(&b, bef->typ, (g32)bef->imm_ganz);
    }
    regs[bef->ziel] = erg;
}

static n64
vm_ausrichten(n64 wert, n64 ausrichtung)
{
    if (ausrichtung <= 1)
    {
        return wert;
    }
    n64 rest = wert % ausrichtung;
    return rest == 0 ? wert : wert + (ausrichtung - rest);
}

static void
vm_ausgabe_schreiben(BIS_speicher_t* speicher, SPF_backend_optionen_t* opt, const char* text, size_t länge)
{
    if (opt->ausgabe != NULL && länge > 0)
    {
        fwrite(text, 1, länge, opt->ausgabe);
    }
    if (opt->ausgabe_puffer != NULL && speicher != NULL)
    {
        for (size_t i = 0; i < länge; ++i)
        {
            bis_sf_hinzufügen(speicher, opt->ausgabe_puffer, text[i]);
        }
    }
}

// Aufbau wie `Dezimalpuffer` in std/ea.sss: wert, stellen, einfach, länge, bytes[512].
// stellen < 0: kürzeste Darstellung, die denselben Wert ergibt (ohne Exponent).
static void
vm_dezimal_bytes(n8* p)
{
    double w;
    long long stellen, einfach, n;
    char b[512];
    memcpy(&w, p, 8);
    memcpy(&stellen, p + 8, 8);
    memcpy(&einfach, p + 16, 8);

    if (w != w) snprintf(b, sizeof(b), "NaN");
    else if (w - w != 0) snprintf(b, sizeof(b), "%s", w > 0 ? "inf" : "-inf");
    else if (stellen >= 0) snprintf(b, sizeof(b), "%.*f", (int)(stellen > 100 ? 100 : stellen), w);
    else
    {
        char e[40], z[24];
        for (int genau = 0; genau < 17; ++genau)
        {
            snprintf(e, sizeof(e), "%.*e", genau, w);
            double d = strtod(e, NULL);
            if (einfach ? (float)d == (float)w : d == w) break;
        }
        const char* q = e;
        int vorzeichen = (*q == '-');
        if (vorzeichen) ++q;
        int k = 0;
        for (; *q != 'e'; ++q) if (*q != '.') z[k++] = *q;
        int x = atoi(q + 1);
        while (k > 1 && z[k - 1] == '0') --k;
        int m = 0;
        if (vorzeichen) b[m++] = '-';
        if (x < 0)
        {
            b[m++] = '0';
            b[m++] = '.';
            for (int i = 0; i < -x - 1; ++i) b[m++] = '0';
            for (int i = 0; i < k; ++i) b[m++] = z[i];
        }
        else
        {
            for (int i = 0; i <= x; ++i) b[m++] = i < k ? z[i] : '0';
            if (k > x + 1)
            {
                b[m++] = '.';
                for (int i = x + 1; i < k; ++i) b[m++] = z[i];
            }
        }
        b[m] = '\0';
    }

    n = (long long)strlen(b);
    memcpy(p + 24, &n, 8);
    memcpy(p + 32, b, (size_t)n);
}

// Eigene Speicherbereiche je Werkbank (z. B. `*Selbst/Symbol`): leben bis `Zerstöre`, danach ungültig
typedef struct SPF_vm_bereich_t
{
    n8* daten;
    n64 größe;
    n64 benutzt;
    n64 eigentümer;
    w32 aktiv;
} SPF_vm_bereich_t;

typedef struct SPF_vm_bereiche_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(SPF_vm_bereich_t) blöcke;
    w32 hat_zerstörte;
    // Läufe mit Fasern (vm_faser.c): ihre lokalen Variablen. Werkbank-Bereiche gibt es dort nicht, `speicher` ist NULL
    n8* fasern; // NULL: keine
    n64 faser_größe;
    const n8* faser_seiten; // je Seite atomar: 1, sobald sie belegt ist
} SPF_vm_bereiche_t;

#define SPF_VM_FASER_SEITE 4096ULL

static n8*
vm_faserbereich(const SPF_vm_bereiche_t* bereiche, n64 adr, n64 größe)
{
    n64 versatz = adr - (n64)(uintptr_t)bereiche->fasern;
    if (größe > bereiche->faser_größe || versatz > bereiche->faser_größe - größe)
    {
        return NULL;
    }
    n64 letzte = größe > 0 ? (versatz + größe - 1) / SPF_VM_FASER_SEITE : 0;
    for (n64 s = versatz / SPF_VM_FASER_SEITE; größe > 0 && s <= letzte; ++s)
    {
        if (!__atomic_load_n(&bereiche->faser_seiten[s], __ATOMIC_ACQUIRE))
        {
            return NULL;
        }
    }
    return bereiche->fasern + versatz;
}

// Alles, was ein Lauf braucht, um nach einem wartenden fremden Aufruf weiterzumachen: im Erkunder gibt die VM
// die Kontrolle ab, statt zu blockieren (k/ffi.md 5.8)
struct SPF_vm_halt_t
{
    BIS_speicher_t* speicher;
    SPF_vm_programm_t* prog;
    g32 start_id;
    n8* mem;
    n64 mem_größe;
    n64 sp;
    n64 standard_umg;
    SPF_vm_wert_t* reg_stapel;
    SPF_vm_rahmen_t* rahmen_stapel;
    n64 max_schritte;
    n64 schritte;
    SPF_backend_optionen_t optionen;
    SPF_vm_bereiche_t bereiche_speicher;
    w32 hat_bereiche;
    // Nur während er wartet
    w32 wartet;
    SPF_ir_typ_e rückgabe_typ; // des wartenden Aufrufs
    SPF_vm_wert_t ergebnis;
    SPF_vm_rahmen_t erster_rahmen; // der Anfang des Interpreters überschreibt Rahmen 0
    g32 tiefe;
    g32 nächster_reg_platz;
};

// Zeiger in Registern und im VM-Speicher sind Host-Adressen (k/ffi.md, 5.2); 0 ist der Nullzeiger
static n64
vm_adresse(const n8* mem, n64 versatz)
{
    return (n64)(uintptr_t)(mem + versatz);
}

// Was in einer Methodentabelle auf die Tabelle `id` zeigt; ohne Tabelle (-1) der Nullzeiger
static n64
vm_tabellen_adresse(const SPF_vm_programm_t* prog, const n8* mem, g64 id)
{
    return id >= 0 ? vm_adresse(mem, bis_sf_wert(&prog->vtable_versätze, (n64)id)) : 0;
}

// Host-Zeiger zu `adr`, wenn die `größe` Bytes dort im VM-Speicher (oder einem aktiven Werkbank-Bereich)
// liegen, sonst NULL. Der reservierte Anfang (Versatz 0) gehört nicht dazu.
static n8*
vm_bereich(n8* mem, n64 mem_größe, const SPF_vm_bereiche_t* bereiche, n64 adr, n64 größe)
{
    // Größe 0 des Speichers: Lauf mit fremdem Code, C liefert auch Zeiger außerhalb des Blocks
    if (mem_größe == SPF_VM_OHNE_GRENZE)
    {
        if (adr < SPF_VM_NULLSEITE)
        {
            return NULL;
        }
        if (bereiche != NULL && bereiche->hat_zerstörte)
        {
            for (n64 i = 0; i < bis_sf_anzahl(&bereiche->blöcke); ++i)
            {
                const SPF_vm_bereich_t* b = bis_sf_element(&bereiche->blöcke, i);
                if (!b->aktiv)
                {
                    n64 anfang = (n64)(uintptr_t)b->daten;
                    if (adr >= anfang && adr - anfang < b->größe)
                    {
                        return NULL;
                    }
                    if (größe > 0 && anfang > adr && anfang - adr < größe)
                    {
                        return NULL;
                    }
                }
            }
        }
        return (n8*)(uintptr_t)adr;
    }
    n64 versatz = adr - (n64)(uintptr_t)mem; // Adressen vor dem Block laufen über und fallen heraus
    if (versatz != 0 && größe <= mem_größe && versatz <= mem_größe - größe)
    {
        return mem + versatz;
    }
    if (bereiche != NULL && bereiche->fasern != NULL)
    {
        return vm_faserbereich(bereiche, adr, größe);
    }
    if (bereiche != NULL)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&bereiche->blöcke); ++i)
        {
            const SPF_vm_bereich_t* b = bis_sf_element(&bereiche->blöcke, i);
            if (!b->aktiv)
            {
                continue;
            }
            n64 b_versatz = adr - (n64)(uintptr_t)b->daten;
            if (größe <= b->größe && b_versatz <= b->größe - größe)
            {
                return b->daten + b_versatz;
            }
        }
    }
    return NULL;
}

static w32
vm_speicher_lesen(n8* mem, n64 mem_größe, const SPF_vm_bereiche_t* bereiche, n64 adr, SPF_ir_typ_e typ, SPF_vm_wert_t* erg)
{
    g64 größe = spf_ir_typ_byte_größe(typ);
    const n8* p = größe > 0 ? vm_bereich(mem, mem_größe, bereiche, adr, (n64)größe) : NULL;
    if (p == NULL)
    {
        return false;
    }

    erg->q = sss_128_neu(0, 0);
    switch (typ)
    {
        case SPF_IR_TYP_G128:
        case SPF_IR_TYP_N128:
            memcpy(&erg->q, p, 16);
            break;
        case SPF_IR_TYP_BOOL:
            erg->g = p[0] != 0 ? 1 : 0;
            break;
        case SPF_IR_TYP_G8:
        {
            g8 v = 0;
            memcpy(&v, p, 1);
            erg->g = (g64)v;
        } break;
        case SPF_IR_TYP_N8:
        {
            n8 v = 0;
            memcpy(&v, p, 1);
            erg->n = (n64)v;
        } break;
        case SPF_IR_TYP_G16:
        {
            g16 v = 0;
            memcpy(&v, p, 2);
            erg->g = (g64)v;
        } break;
        case SPF_IR_TYP_N16:
        {
            n16 v = 0;
            memcpy(&v, p, 2);
            erg->n = (n64)v;
        } break;
        case SPF_IR_TYP_G32:
        {
            g32 v = 0;
            memcpy(&v, p, 4);
            erg->g = (g64)v;
        } break;
        case SPF_IR_TYP_N32:
        {
            n32 v = 0;
            memcpy(&v, p, 4);
            erg->n = (n64)v;
        } break;
        case SPF_IR_TYP_D32:
        {
            d32 v = 0.0f;
            memcpy(&v, p, 4);
            erg->d = (d64)v;
        } break;
        case SPF_IR_TYP_G64:
        case SPF_IR_TYP_N64:
        case SPF_IR_TYP_ZEIGER:
            memcpy(&erg->n, p, 8);
            break;
        case SPF_IR_TYP_D64:
            memcpy(&erg->d, p, 8);
            break;
        default:
            if (!spf_ir_typ_ist_bündel(typ))
            {
                return false;
            }
            memcpy(&erg->b, p, 16);
            break;
    }
    return true;
}

static w32
vm_speicher_schreiben(n8* mem, n64 mem_größe, const SPF_vm_bereiche_t* bereiche, n64 adr, SPF_ir_typ_e typ, SPF_vm_wert_t wert)
{
    g64 größe = spf_ir_typ_byte_größe(typ);
    n8* p = größe > 0 ? vm_bereich(mem, mem_größe, bereiche, adr, (n64)größe) : NULL;
    if (p == NULL)
    {
        return false;
    }

    switch (typ)
    {
        case SPF_IR_TYP_G128:
        case SPF_IR_TYP_N128:
            memcpy(p, &wert.q, 16);
            break;
        case SPF_IR_TYP_BOOL:
            p[0] = wert.g != 0 ? 1 : 0;
            break;
        case SPF_IR_TYP_G8:
        {
            g8 v = (g8)wert.g;
            memcpy(p, &v, 1);
        } break;
        case SPF_IR_TYP_N8:
        {
            n8 v = (n8)wert.n;
            memcpy(p, &v, 1);
        } break;
        case SPF_IR_TYP_G16:
        {
            g16 v = (g16)wert.g;
            memcpy(p, &v, 2);
        } break;
        case SPF_IR_TYP_N16:
        {
            n16 v = (n16)wert.n;
            memcpy(p, &v, 2);
        } break;
        case SPF_IR_TYP_G32:
        {
            g32 v = (g32)wert.g;
            memcpy(p, &v, 4);
        } break;
        case SPF_IR_TYP_N32:
        {
            n32 v = (n32)wert.n;
            memcpy(p, &v, 4);
        } break;
        case SPF_IR_TYP_D32:
        {
            d32 v = (d32)wert.d;
            memcpy(p, &v, 4);
        } break;
        case SPF_IR_TYP_G64:
        case SPF_IR_TYP_N64:
        case SPF_IR_TYP_ZEIGER:
            memcpy(p, &wert.n, 8);
            break;
        case SPF_IR_TYP_D64:
            memcpy(p, &wert.d, 8);
            break;
        default:
            if (!spf_ir_typ_ist_bündel(typ))
            {
                return false;
            }
            memcpy(p, &wert.b, 16);
            break;
    }
    return true;
}

// Bytes und Länge des Text-Verbunds an `adr`; `unwahr`, wenn er oder seine Bytes außerhalb liegen
static w32
vm_text_lesen(n8* mem, n64 mem_größe, const SPF_vm_bereiche_t* bereiche, n64 adr, const char** daten, n64* länge)
{
    const n8* verbund = vm_bereich(mem, mem_größe, bereiche, adr, 16);
    if (verbund == NULL)
    {
        return false;
    }
    n64 werte[2];
    memcpy(werte, verbund, sizeof(werte));
    *daten = "";
    *länge = werte[1];
    if (werte[1] == 0)
    {
        return true;
    }
    const n8* bytes = vm_bereich(mem, mem_größe, bereiche, werte[0], werte[1]);
    *daten = (const char*)bytes;
    return bytes != NULL;
}

// SPF_IR_OP_MATHE: gerechnet wird in double, D32 rundet der Aufrufer
static d64
vm_mathe(SPF_mathe_e funktion, d64 x, d64 y)
{
    switch (funktion)
    {
        case SPF_MATHE_WURZEL: return sqrt(x);
        case SPF_MATHE_SIN: return sin(x);
        case SPF_MATHE_KOS: return cos(x);
        case SPF_MATHE_TAN: return tan(x);
        case SPF_MATHE_ASIN: return asin(x);
        case SPF_MATHE_AKOS: return acos(x);
        case SPF_MATHE_ATAN: return atan(x);
        case SPF_MATHE_EXP: return exp(x);
        case SPF_MATHE_LOG: return log(x);
        case SPF_MATHE_LOG2: return log2(x);
        case SPF_MATHE_LOG10: return log10(x);
        case SPF_MATHE_BODEN: return floor(x);
        case SPF_MATHE_DECKE: return ceil(x);
        case SPF_MATHE_RUNDE: return round(x);
        case SPF_MATHE_ABS: return fabs(x);
        case SPF_MATHE_ATAN2: return atan2(x, y);
        case SPF_MATHE_POTENZ: return pow(x, y);
        case SPF_MATHE_ANZAHL: break;
    }
    return 0.0;
}

// Atomare Operation auf einer 32- oder 64-Bit-Ganzzahl; `alt` erhält den vorherigen Wert
static w32
vm_atomar(
    n8* mem, n64 mem_größe, const SPF_vm_bereiche_t* bereiche, SPF_ir_op_e op, SPF_ir_typ_e typ, n64 adr,
    SPF_vm_wert_t wert, SPF_vm_wert_t neu, SPF_vm_wert_t* alt)
{
    g64 größe = spf_ir_typ_byte_größe(typ);
    n8* p = (größe == 4 || größe == 8) ? vm_bereich(mem, mem_größe, bereiche, adr, (n64)größe) : NULL;
    if (p == NULL || ((uintptr_t)p % (uintptr_t)größe) != 0)
    {
        return false;
    }

#define VM_ATOMAR(T)                                                                     \
    do                                                                                   \
    {                                                                                    \
        T* ziel = (T*)(void*)p;                                                          \
        T w = (T)wert.n;                                                                 \
        T v = 0;                                                                         \
        switch (op)                                                                      \
        {                                                                                \
            case SPF_IR_OP_ATOMAR_LADEN:     v = __atomic_load_n(ziel, __ATOMIC_SEQ_CST); break;      \
            case SPF_IR_OP_ATOMAR_SPEICHERN: __atomic_store_n(ziel, w, __ATOMIC_SEQ_CST); break;      \
            case SPF_IR_OP_ATOMAR_ADDIEREN:  v = __atomic_fetch_add(ziel, w, __ATOMIC_SEQ_CST); break; \
            case SPF_IR_OP_ATOMAR_TAUSCHEN:  v = __atomic_exchange_n(ziel, w, __ATOMIC_SEQ_CST); break; \
            default:                                                                     \
                v = w;                                                                   \
                __atomic_compare_exchange_n(                                             \
                    ziel, &v, (T)neu.n, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);      \
                break;                                                                   \
        }                                                                                \
        alt->q = sss_128_neu(0, 0);                                                      \
        if (spf_ir_typ_ist_vorzeichenlos(typ)) alt->n = (n64)v;                          \
        else alt->g = sizeof(T) == 4 ? (g64)(int32_t)v : (g64)v;                         \
    } while (0)

    if (größe == 4) VM_ATOMAR(uint32_t);
    else VM_ATOMAR(uint64_t);
#undef VM_ATOMAR
    return true;
}

static SPF_vm_wert_t
vm_wert_wandeln(SPF_vm_wert_t wert, SPF_ir_typ_e von, SPF_ir_typ_e nach)
{
    SPF_vm_wert_t erg = { .q = { 0, 0 } };

    if (spf_ir_typ_ist_128(nach))
    {
        if (spf_ir_typ_ist_128(von))
        {
            erg.q = wert.q;
        }
        else if (spf_ir_typ_ist_dezimal(von))
        {
            erg.q = sss_128_von_double(wert.d, nach == SPF_IR_TYP_G128);
        }
        else
        {
            w32 negativ = !spf_ir_typ_ist_vorzeichenlos(von) && von != SPF_IR_TYP_BOOL && wert.g < 0;
            erg.q = sss_128_neu(wert.n, negativ ? ~0ULL : 0);
        }
        return erg;
    }
    if (spf_ir_typ_ist_128(von))
    {
        if (spf_ir_typ_ist_dezimal(nach))
        {
            d64 d = sss_128_nach_double(wert.q, von == SPF_IR_TYP_G128);
            erg.d = (nach == SPF_IR_TYP_D32) ? (d64)(d32)d : d;
            return erg;
        }
        if (nach == SPF_IR_TYP_BOOL)
        {
            erg.g = sss_128_null(wert.q) ? 0 : 1;
            return erg;
        }
        // Schmaleres Ziel: die untere Hälfte, wie aus einem 64-Bit-Wert
        von = SPF_IR_TYP_N64;
    }

    if (spf_ir_typ_ist_dezimal(nach))
    {
        if (spf_ir_typ_ist_dezimal(von))
        {
            erg.d = (nach == SPF_IR_TYP_D32) ? (d64)(d32)wert.d : wert.d;
        }
        else if (spf_ir_typ_ist_vorzeichenlos(von))
        {
            erg.d = (d64)wert.n;
        }
        else
        {
            erg.d = (d64)wert.g;
        }
        if (nach == SPF_IR_TYP_D32) erg.d = (d64)(d32)erg.d;
        return erg;
    }

    if (nach == SPF_IR_TYP_BOOL)
    {
        if (spf_ir_typ_ist_dezimal(von))
        {
            erg.g = (wert.d != 0.0) ? 1 : 0;
        }
        else
        {
            erg.g = (wert.n != 0) ? 1 : 0;
        }
        return erg;
    }

    g64 ganz = 0;
    if (spf_ir_typ_ist_dezimal(von))
    {
        ganz = bis_dezimal_nach_ganz(wert.d);
    }
    else if (spf_ir_typ_ist_vorzeichenlos(von))
    {
        ganz = (g64)wert.n;
    }
    else
    {
        ganz = wert.g;
    }

    switch (nach)
    {
        case SPF_IR_TYP_G8:  erg.g = (g64)(g8)ganz; break;
        case SPF_IR_TYP_G16: erg.g = (g64)(g16)ganz; break;
        case SPF_IR_TYP_G32: erg.g = (g64)(g32)ganz; break;
        case SPF_IR_TYP_G64: erg.g = ganz; break;
        case SPF_IR_TYP_N8:  erg.n = (n64)(n8)ganz; break;
        case SPF_IR_TYP_N16: erg.n = (n64)(n16)ganz; break;
        case SPF_IR_TYP_N32: erg.n = (n64)(n32)ganz; break;
        case SPF_IR_TYP_N64: erg.n = (n64)ganz; break;
        default:             erg.g = ganz; break;
    }

    return erg;
}

SPF_vm_programm_t*
spf_vm_programm_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_vm_programm_t* erg = (SPF_vm_programm_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_vm_programm_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_vm_programm_t));
    }
    return erg;
}

void
spf_vm_programm_init(BIS_speicher_t* speicher, SPF_vm_programm_t* programm)
{
    if (speicher == NULL || programm == NULL)
    {
        return;
    }

    memset(programm, 0, sizeof(SPF_vm_programm_t));
    bis_sf_init(&programm->befehle);
    bis_sf_init(&programm->orte);
    bis_sf_init(&programm->herkunft);
    bis_sf_init(&programm->rufstellen);
    bis_sf_init(&programm->routinen);
    programm->routinen_nach_name = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, programm->routinen_nach_name, 32);
    bis_sf_init(&programm->aufruf_argumente);
    bis_sf_init(&programm->aufruf_argument_typen);
    bis_sf_init(&programm->global_versätze);
    bis_sf_init(&programm->vtable_versätze);
    bis_sf_init(&programm->vtable_einträge);
    bis_sf_init(&programm->texte);
    bis_sf_init(&programm->text_versätze);
    bis_sf_init(&programm->text_plätze);
    bis_sf_init(&programm->bibliotheken);
    programm->globale_bytes = 16; // Adresse 0 bleibt als Nullzeiger reserviert
    programm->haupt_routine_id = SPF_IR_ROUTINE_UNGÜLTIG;
    programm->init_routine_id = SPF_IR_ROUTINE_UNGÜLTIG;
}

static void
vm_befehl_anfügen(BIS_speicher_t* speicher, SPF_vm_programm_t* prog, SPF_vm_befehl_t befehl, SPF_ir_ort_t ort)
{
    bis_sf_hinzufügen(speicher, &prog->befehle, befehl);
    bis_sf_hinzufügen(speicher, &prog->orte, ort);
}

// Für ein Profil: Rufstelle aller Befehle, die noch keine haben
static void
vm_herkunft_auffüllen(BIS_speicher_t* speicher, SPF_vm_programm_t* prog, g32 rufstelle)
{
    while (prog->modul->profil && bis_sf_anzahl(&prog->herkunft) < bis_sf_anzahl(&prog->befehle))
    {
        bis_sf_hinzufügen(speicher, &prog->herkunft, rufstelle);
    }
}

// Linearisiert eine Routine in flachen Bytecode und hängt sie an
static void
vm_routine_übersetzen(BIS_speicher_t* speicher, SPF_vm_programm_t* prog, SPF_ir_routine_t* ir_r)
{
    n64 anfang_ns = bis_bs_zeit_ns(NULL);
    SPF_vm_routine_t* vm_r = bis_sf_anfügen(speicher, &prog->routinen);
    vm_r->id = ir_r->id;
    vm_r->ir = ir_r;
    vm_r->name = ir_r->name;
    vm_r->rückgabe_typ = ir_r->rückgabe_typ;
    vm_r->code_start = (g32)bis_sf_anzahl(&prog->befehle);
    vm_r->register_anzahl = ir_r->nächste_wert_id;
    vm_r->parameter_anzahl = (g32)bis_sf_anzahl(&ir_r->parameter_typen);
    vm_r->arg_pool_start = (g32)bis_sf_anzahl(&prog->aufruf_argumente);
    vm_r->ist_fremd = ir_r->ist_fremd;
    vm_r->ist_c_variadisch = ir_r->ist_c_variadisch;
    vm_r->ist_c_zeiger = ir_r->ist_c_zeiger;
    vm_r->liefert_fehlerstelle = spf_ir_liefert_fehlerstelle(ir_r);
    vm_r->rückgabe_anzahl = ir_r->fremd_rückgabe_anzahl;
    vm_r->rückgabe_klassen[0] = ir_r->fremd_rückgabe_klassen[0];
    vm_r->rückgabe_klassen[1] = ir_r->fremd_rückgabe_klassen[1];
    vm_r->parameter_stapel = NULL;
    if (ir_r->ist_fremd && bis_sf_anzahl(&ir_r->parameter_stapel) > 0)
    {
        n64 st_anz = bis_sf_anzahl(&ir_r->parameter_stapel);
        vm_r->parameter_stapel = speicher->Anfordern(speicher, (g64)st_anz * (g64)sizeof(n8));
        for (n64 sk = 0; sk < st_anz; ++sk)
        {
            vm_r->parameter_stapel[sk] = bis_sf_wert(&ir_r->parameter_stapel, sk) != 0;
        }
    }
    vm_r->fremd_symbol = ir_r->fremd_symbol;
    vm_r->fremd_bibliothek = ir_r->fremd_bibliothek;
    vm_r->rückgabe_ist_nische = ir_r->rückgabe_ist_nische;
    vm_r->parameter_nischen = 0;
    for (n64 k = 0; k < bis_sf_anzahl(&ir_r->parameter_nische) && k < SPF_FREMD_RÜCKRUF_MAX_PARAMETER; ++k)
    {
        vm_r->parameter_nischen |= bis_sf_wert(&ir_r->parameter_nische, k) ? 1U << k : 0;
    }
    vm_r->parameter_typen = NULL;
    if (vm_r->parameter_anzahl > 0)
    {
        vm_r->parameter_typen = speicher->Anfordern(
            speicher, (g64)vm_r->parameter_anzahl * (g64)sizeof(SPF_ir_typ_e));
        for (g32 k = 0; k < vm_r->parameter_anzahl; ++k)
        {
            vm_r->parameter_typen[k] = bis_sf_wert(&ir_r->parameter_typen, (n64)k);
        }
    }

    n64 arg_anz = bis_sf_anzahl(&ir_r->aufruf_argumente);
    for (n64 k = 0; k < arg_anz; ++k)
    {
        g32 arg_wert = bis_sf_wert(&ir_r->aufruf_argumente, k);
        bis_sf_hinzufügen(speicher, &prog->aufruf_argumente, arg_wert);
        bis_sf_hinzufügen(speicher, &prog->aufruf_argument_typen,
            arg_wert >= 0 && (n64)arg_wert < bis_sf_anzahl(&ir_r->wert_typen)
                ? bis_sf_wert(&ir_r->wert_typen, (n64)arg_wert) : SPF_IR_TYP_G64);
    }

    n64 block_anz = bis_sf_anzahl(&ir_r->blöcke);
    g32* block_pc = (g32*)speicher->Anfordern(speicher, (g64)(block_anz > 0 ? block_anz : 1) * (g64)sizeof(g32));
    g32 max_parallel_kopien = 0;
    g32 herkunft = 0;

    // Pass A: Befehle ausgeben und Block-PCs merken (inkl. Parallel-Kopie fuer Block-Parameter)
    for (n64 b_idx = 0; b_idx < block_anz; ++b_idx)
    {
        block_pc[b_idx] = (g32)bis_sf_anzahl(&prog->befehle);
        SPF_ir_block_t* b = bis_sf_element(&ir_r->blöcke, b_idx);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);

        // Was der Optimierer erzeugt hat, gehört zur Anweisung davor, am Blockanfang zur nächsten
        vm_herkunft_auffüllen(speicher, prog, herkunft);
        herkunft = 0;
        for (n64 a_idx = 0; a_idx < a_anz && herkunft == 0 && prog->modul->profil; ++a_idx)
        {
            herkunft = ((SPF_ir_anweisung_t*)bis_sf_element(&b->anweisungen, a_idx))->rufstelle;
        }

        for (n64 a_idx = 0; a_idx < a_anz; ++a_idx)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, a_idx);
            vm_herkunft_auffüllen(speicher, prog, herkunft);
            herkunft = ia->rufstelle > 0 ? ia->rufstelle : herkunft;

            if (ia->op == SPF_IR_OP_SPRUNG && ia->arg_anzahl > 0)
            {
                SPF_ir_block_t* ziel_b = bis_sf_element(&ir_r->blöcke, (n64)ia->block_dann);
                g32 tmp_basis = ir_r->nächste_wert_id;
                if (ia->arg_anzahl > max_parallel_kopien)
                {
                    max_parallel_kopien = ia->arg_anzahl;
                }
                // Zuerst alle Quellen in temporaere Register sichern (zyklenfreie Parallel-Kopie!)
                for (g32 k = 0; k < ia->arg_anzahl; ++k)
                {
                    g32 quelle = bis_sf_wert(&ir_r->aufruf_argumente, (n64)(ia->arg_start + k));
                    SPF_vm_befehl_t kop = {
                        .op = SPF_IR_OP_KOPIE,
                        .typ = SPF_IR_TYP_G64,
                        .ziel = tmp_basis + k,
                        .a = quelle,
                        .b = SPF_IR_WERT_UNGÜLTIG,
                    };
                    vm_befehl_anfügen(speicher, prog, kop, ia->ort);
                }
                for (g32 k = 0; k < ia->arg_anzahl; ++k)
                {
                    g32 param_id = bis_sf_wert(&ziel_b->parameter, (n64)k);
                    SPF_vm_befehl_t kop = {
                        .op = SPF_IR_OP_KOPIE,
                        .typ = SPF_IR_TYP_G64,
                        .ziel = param_id,
                        .a = tmp_basis + k,
                        .b = SPF_IR_WERT_UNGÜLTIG,
                    };
                    vm_befehl_anfügen(speicher, prog, kop, ia->ort);
                }
            }

            if (ia->op == SPF_IR_OP_VERZWEIGUNG && (ia->arg_anzahl > 0 || ia->sonst_arg_anzahl > 0))
            {
                g32 verz_pc = (g32)bis_sf_anzahl(&prog->befehle);
                SPF_vm_befehl_t verz = {
                    .op = SPF_IR_OP_VERZWEIGUNG,
                    .typ = ia->typ,
                    .ziel = SPF_IR_WERT_UNGÜLTIG,
                    .a = ia->op1,
                    .b = ia->block_dann,
                    .imm_ganz = ia->block_sonst,
                };
                vm_befehl_anfügen(speicher, prog, verz, ia->ort);

                // Kanten-Trampolin fuer Dann-Zweig (mit negativ kodiertem fertigen PC)
                if (ia->arg_anzahl > 0)
                {
                    g32 tramp_pc = (g32)bis_sf_anzahl(&prog->befehle);
                    SPF_vm_befehl_t* vz = bis_sf_element(&prog->befehle, (n64)verz_pc);
                    vz->b = -1 - tramp_pc;

                    SPF_ir_block_t* ziel_b = bis_sf_element(&ir_r->blöcke, (n64)ia->block_dann);
                    g32 tmp_basis = ir_r->nächste_wert_id;
                    if (ia->arg_anzahl > max_parallel_kopien)
                    {
                        max_parallel_kopien = ia->arg_anzahl;
                    }
                    for (g32 k = 0; k < ia->arg_anzahl; ++k)
                    {
                        g32 quelle = bis_sf_wert(&ir_r->aufruf_argumente, (n64)(ia->arg_start + k));
                        SPF_vm_befehl_t kop = { .op = SPF_IR_OP_KOPIE, .typ = SPF_IR_TYP_G64, .ziel = tmp_basis + k, .a = quelle, .b = SPF_IR_WERT_UNGÜLTIG };
                        vm_befehl_anfügen(speicher, prog, kop, ia->ort);
                    }
                    for (g32 k = 0; k < ia->arg_anzahl; ++k)
                    {
                        g32 param_id = bis_sf_wert(&ziel_b->parameter, (n64)k);
                        SPF_vm_befehl_t kop = { .op = SPF_IR_OP_KOPIE, .typ = SPF_IR_TYP_G64, .ziel = param_id, .a = tmp_basis + k, .b = SPF_IR_WERT_UNGÜLTIG };
                        vm_befehl_anfügen(speicher, prog, kop, ia->ort);
                    }
                    SPF_vm_befehl_t jmp = { .op = SPF_IR_OP_SPRUNG, .ziel = SPF_IR_WERT_UNGÜLTIG, .a = ia->block_dann, .b = SPF_IR_WERT_UNGÜLTIG };
                    vm_befehl_anfügen(speicher, prog, jmp, ia->ort);
                }

                // Kanten-Trampolin fuer Sonst-Zweig
                if (ia->sonst_arg_anzahl > 0)
                {
                    g32 tramp_pc = (g32)bis_sf_anzahl(&prog->befehle);
                    SPF_vm_befehl_t* vz = bis_sf_element(&prog->befehle, (n64)verz_pc);
                    vz->imm_ganz = (g64)(-1 - tramp_pc);

                    SPF_ir_block_t* ziel_b = bis_sf_element(&ir_r->blöcke, (n64)ia->block_sonst);
                    g32 tmp_basis = ir_r->nächste_wert_id;
                    if (ia->sonst_arg_anzahl > max_parallel_kopien)
                    {
                        max_parallel_kopien = ia->sonst_arg_anzahl;
                    }
                    for (g32 k = 0; k < ia->sonst_arg_anzahl; ++k)
                    {
                        g32 quelle = bis_sf_wert(&ir_r->aufruf_argumente, (n64)(ia->sonst_arg_start + k));
                        SPF_vm_befehl_t kop = { .op = SPF_IR_OP_KOPIE, .typ = SPF_IR_TYP_G64, .ziel = tmp_basis + k, .a = quelle, .b = SPF_IR_WERT_UNGÜLTIG };
                        vm_befehl_anfügen(speicher, prog, kop, ia->ort);
                    }
                    for (g32 k = 0; k < ia->sonst_arg_anzahl; ++k)
                    {
                        g32 param_id = bis_sf_wert(&ziel_b->parameter, (n64)k);
                        SPF_vm_befehl_t kop = { .op = SPF_IR_OP_KOPIE, .typ = SPF_IR_TYP_G64, .ziel = param_id, .a = tmp_basis + k, .b = SPF_IR_WERT_UNGÜLTIG };
                        vm_befehl_anfügen(speicher, prog, kop, ia->ort);
                    }
                    SPF_vm_befehl_t jmp = { .op = SPF_IR_OP_SPRUNG, .ziel = SPF_IR_WERT_UNGÜLTIG, .a = ia->block_sonst, .b = SPF_IR_WERT_UNGÜLTIG };
                    vm_befehl_anfügen(speicher, prog, jmp, ia->ort);
                }
                continue;
            }

            SPF_vm_befehl_t bef = {
                .op = ia->op,
                .typ = ia->typ,
                .ziel = ia->ziel,
                .a = ia->op1,
                .b = ia->op2,
                .imm_ganz = ia->ganz_wert,
                .imm_hoch = ia->ganz_hoch,
                .imm_dezimal = ia->dezimal_wert,
                .arg_start = vm_r->arg_pool_start + ia->arg_start,
                .arg_anzahl = ia->arg_anzahl,
                .panik_routine = ia->panik_routine,
            };

            if (ia->op == SPF_IR_OP_SPRUNG)
            {
                bef.a = ia->block_dann; // Wird in Pass B auf PC gepatcht
            }
            else if (ia->op == SPF_IR_OP_VERZWEIGUNG)
            {
                bef.b = ia->block_dann;        // Dann-Block
                bef.imm_ganz = ia->block_sonst; // Sonst-Block
            }
            else if (ia->op == SPF_IR_OP_KONST_TEXT)
            {
                bef.imm_ganz = bis_sf_wert(&prog->text_plätze, (n64)ia->ganz_wert);
            }
            else if (ia->op >= SPF_IR_OP_GLEICH && ia->op <= SPF_IR_OP_GRÖSSER_GLEICH)
            {
                if (ia->op1 >= 0 && (n64)ia->op1 < bis_sf_anzahl(&ir_r->wert_typen))
                {
                    bef.imm_ganz = (g64)bis_sf_wert(&ir_r->wert_typen, (n64)ia->op1);
                }
                else
                {
                    bef.imm_ganz = (g64)SPF_IR_TYP_G64;
                }
            }
            else if (ia->op == SPF_IR_OP_BÜNDEL_RECHNEN || ia->op == SPF_IR_OP_BÜNDEL_BITS)
            {
                bef.imm_hoch = (g64)bis_sf_wert(&ir_r->wert_typen, (n64)ia->op1);
            }
            else if (ia->op == SPF_IR_OP_PROZESSOR_KANN)
            {
                // Die VM rechnet in Hälften und führt jede Routine aus
                bef.op = SPF_IR_OP_KONST_BOOL;
                bef.imm_ganz = 1;
            }

            if (ia->rufstelle > 0)
            {
                SPF_vm_rufort_t ruf = { .pc = (g32)bis_sf_anzahl(&prog->befehle), .rufstelle = ia->rufstelle };
                bis_sf_hinzufügen(speicher, &prog->rufstellen, ruf);
            }
            vm_befehl_anfügen(speicher, prog, bef, ia->ort);
        }
    }

    vm_herkunft_auffüllen(speicher, prog, herkunft);

    vm_r->register_anzahl = ir_r->nächste_wert_id + max_parallel_kopien;
    vm_r->code_anzahl = (g32)bis_sf_anzahl(&prog->befehle) - vm_r->code_start;

    // Pass B: Block-IDs in Sprung-/Verzweigungsbefehlen auf absolute PCs patchen
    for (g32 pc = vm_r->code_start; pc < vm_r->code_start + vm_r->code_anzahl; ++pc)
    {
        SPF_vm_befehl_t* bef = bis_sf_element(&prog->befehle, (n64)pc);
        if (bef->op == SPF_IR_OP_SPRUNG)
        {
            bef->a = block_pc[bef->a];
        }
        else if (bef->op == SPF_IR_OP_VERZWEIGUNG)
        {
            bef->b = bef->b < 0 ? (-1 - bef->b) : block_pc[bef->b];
            bef->imm_ganz = bef->imm_ganz < 0 ? (-1 - bef->imm_ganz) : (g64)block_pc[bef->imm_ganz];
        }
    }

    if (vm_r->name.daten != NULL && vm_r->name.größe > 0)
    {
        bis_tabelle_setzen(speicher, prog->routinen_nach_name, vm_r->name, vm_r);
    }
    ir_r->backend_bytes = (n64)vm_r->code_anzahl * (n64)sizeof(SPF_vm_befehl_t);
    ir_r->backend_ns = bis_bs_zeit_ns(NULL) - anfang_ns;
}

void*
spf_vm_übersetzen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, SPF_diagnostik_t* diagnostik)
{
    if (speicher == NULL || modul == NULL)
    {
        return NULL;
    }

    if (!spf_ir_modul_prüfen(speicher, modul, diagnostik) ||
        (spf_ir_breite_bündel_teilen(speicher, modul, 0, SPF_PROZESSOR_GRUND) &&
         !spf_ir_modul_prüfen(speicher, modul, diagnostik)))
    {
        return NULL;
    }

    SPF_vm_programm_t* prog = spf_vm_programm_erstellen(speicher);
    spf_vm_programm_init(speicher, prog);
    prog->haupt_routine_id = modul->haupt_routine_id;
    prog->init_routine_id = modul->init_routine_id;
    prog->sicherheits_modus = modul->sicherheits_modus;
    prog->umgebung_größe = modul->umgebung_größe;
    prog->modul = modul;
    for (n64 i = 0; i < bis_sf_anzahl(&modul->bibliotheken); ++i)
    {
        bis_sf_hinzufügen(speicher, &prog->bibliotheken, bis_sf_wert(&modul->bibliotheken, i));
    }

    // 1. String-Pool uebernehmen
    n64 text_anz = bis_sf_anzahl(&modul->texte);
    for (n64 i = 0; i < text_anz; ++i)
    {
        bis_sf_hinzufügen(speicher, &prog->texte, bis_sf_wert(&modul->texte, i));
    }

    // 2. Globale Variablen im linearen Speicher anordnen (Offset >= 16)
    n64 versatz = 16;
    n64 glob_anz = bis_sf_anzahl(&modul->globale);
    for (n64 i = 0; i < glob_anz; ++i)
    {
        SPF_ir_global_t* g = bis_sf_element(&modul->globale, i);
        n64 ausr = g->ausrichtung > 0 ? (n64)g->ausrichtung : 8;
        versatz = vm_ausrichten(versatz, ausr);
        bis_sf_hinzufügen(speicher, &prog->global_versätze, versatz);
        versatz += g->byte_größe > 0 ? (n64)g->byte_größe : 8;
    }
    // 2b. VTables im linearen Speicher anordnen (je 8 Byte pro Methoden-Slot, dann je Obervertrag)
    n64 vt_anz = bis_sf_anzahl(&modul->vtables);
    for (n64 vi = 0; vi < vt_anz; ++vi)
    {
        SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, vi);
        versatz = vm_ausrichten(versatz, 8);
        bis_sf_hinzufügen(speicher, &prog->vtable_versätze, versatz);
        n64 m_anz = bis_sf_anzahl(&vt->methoden_ids);
        for (n64 mi = 0; mi < m_anz; ++mi)
        {
            SPF_vm_vtable_init_t ve = {
                .versatz = versatz,
                .id = (g64)bis_sf_wert(&vt->methoden_ids, mi),
            };
            bis_sf_hinzufügen(speicher, &prog->vtable_einträge, ve);
            versatz += 8;
        }
        n64 o_anz = bis_sf_anzahl(&vt->ober_ids);
        for (n64 oi = 0; oi < o_anz; ++oi)
        {
            SPF_vm_vtable_init_t ve = {
                .versatz = versatz,
                .id = (g64)bis_sf_wert(&vt->ober_ids, oi),
                .ist_tabelle = true,
            };
            bis_sf_hinzufügen(speicher, &prog->vtable_einträge, ve);
            versatz += 8;
        }
        if (m_anz + o_anz == 0) versatz += 8;
    }
    // 2c. Textbytes im linearen Speicher anordnen (je mit abschließendem Nullbyte)
    for (n64 i = 0; i < text_anz; ++i)
    {
        if (i < bis_sf_anzahl(&modul->texte_binär) && bis_sf_wert(&modul->texte_binär, i) != 0)
        {
            versatz = vm_ausrichten(versatz, 8);
        }
        bis_sf_hinzufügen(speicher, &prog->text_versätze, versatz);
        bis_sf_hinzufügen(speicher, &prog->text_plätze, (g64)i);
        versatz += (n64)bis_sf_wert(&prog->texte, i).größe + 1;
    }
    // 2d. Text-Verbunde { daten; länge }; Werte schreibt der Start des Laufs
    versatz = vm_ausrichten(versatz, 8);
    prog->text_verbunde = versatz;
    versatz += text_anz * 16;
    prog->globale_bytes = vm_ausrichten(versatz, 16);

    // 3. Routinen übersetzen
    for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        vm_routine_übersetzen(speicher, prog, bis_sf_element(&modul->routinen, i));
    }

    return prog;
}

// Schreibt die Bytes eines Textes und seinen Verbund { daten; länge } in den Speicher des Laufs
static void
vm_text_ablegen(n8* mem, n64 ziel, n64 verbund, BIS_text_t text)
{
    if (text.größe > 0)
    {
        memcpy(mem + ziel, text.daten, (size_t)text.größe);
    }
    n64 werte[2] = { vm_adresse(mem, ziel), text.größe > 0 ? (n64)text.größe : 0 };
    memcpy(mem + verbund, werte, sizeof(werte));
}

w32
spf_vm_nachreichen(
    BIS_speicher_t* speicher, const SPF_vm_ebene_t* ebene, SPF_diagnostik_t* diagnostik, BIS_text_t* fehler)
{
    const vm_rückruf_kontext_t* k = ebene->kontext;
    SPF_vm_programm_t* prog = k->prog;
    SPF_ir_modul_t* modul = prog->modul;
    n64 neu = bis_sf_anzahl(&prog->routinen);
    spf_ir_breite_bündel_teilen(speicher, modul, neu, SPF_PROZESSOR_GRUND);
    if (!spf_ir_routinen_prüfen(speicher, modul, neu, diagnostik))
    {
        *fehler = bis_text("Der Aufruf ergibt keinen gültigen Zwischencode");
        return false;
    }

    // Erst rechnen, ob alles passt, dann in derselben Reihenfolge belegen
    n64 platz = prog->nachreichen_frei;
    n64 erste_vtable = bis_sf_anzahl(&prog->vtable_versätze);
    for (w32 belegen = false; ; belegen = true)
    {
        n64 v = prog->nachreichen_frei;
        for (n64 i = bis_sf_anzahl(&prog->global_versätze); i < bis_sf_anzahl(&modul->globale); ++i)
        {
            const SPF_ir_global_t* g = bis_sf_element(&modul->globale, i);
            v = vm_ausrichten(v, g->ausrichtung > 0 ? (n64)g->ausrichtung : 8);
            if (belegen)
            {
                bis_sf_hinzufügen(speicher, &prog->global_versätze, v);
            }
            v += g->byte_größe > 0 ? (n64)g->byte_größe : 8;
        }
        for (n64 i = bis_sf_anzahl(&prog->vtable_versätze); i < bis_sf_anzahl(&modul->vtables); ++i)
        {
            const SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, i);
            v = vm_ausrichten(v, 8);
            if (belegen)
            {
                bis_sf_hinzufügen(speicher, &prog->vtable_versätze, v);
                for (n64 m = 0; m < bis_sf_anzahl(&vt->methoden_ids); ++m)
                {
                    g64 id = (g64)bis_sf_wert(&vt->methoden_ids, m);
                    memcpy(k->mem + v + m * 8, &id, sizeof(id));
                }
            }
            v += 8 * (bis_sf_anzahl(&vt->methoden_ids) + bis_sf_anzahl(&vt->ober_ids) + 1);
        }
        // Eine Tabelle kann auf eine spätere verweisen: erst jetzt steht fest, wo jede liegt
        for (n64 i = erste_vtable; belegen && i < bis_sf_anzahl(&modul->vtables); ++i)
        {
            const SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, i);
            n64 ab = bis_sf_wert(&prog->vtable_versätze, i) + 8 * bis_sf_anzahl(&vt->methoden_ids);
            for (n64 o = 0; o < bis_sf_anzahl(&vt->ober_ids); ++o)
            {
                n64 adresse = vm_tabellen_adresse(prog, k->mem, bis_sf_wert(&vt->ober_ids, o));
                memcpy(k->mem + ab + o * 8, &adresse, sizeof(adresse));
            }
        }
        for (n64 i = bis_sf_anzahl(&prog->texte); i < bis_sf_anzahl(&modul->texte); ++i)
        {
            BIS_text_t text = bis_sf_wert(&modul->texte, i);
            // `KONST_TEXT` rechnet in Schritten von 16 Bytes ab `text_verbunde`
            v = prog->text_verbunde + vm_ausrichten(v - prog->text_verbunde, 16);
            if (belegen)
            {
                bis_sf_hinzufügen(speicher, &prog->texte, text);
                bis_sf_hinzufügen(speicher, &prog->text_versätze, v + 16);
                bis_sf_hinzufügen(speicher, &prog->text_plätze, (g64)((v - prog->text_verbunde) / 16));
                vm_text_ablegen(k->mem, v + 16, v, text);
            }
            v += 16 + (n64)text.größe + 1;
        }
        platz = v;
        if (belegen)
        {
            break;
        }
        if (platz > prog->nachreichen_ende)
        {
            *fehler = bis_text("Der Platz für weitere Aufrufe ist verbraucht; ein neuer Lauf hat wieder welchen");
            return false;
        }
    }
    prog->nachreichen_frei = platz;

    for (n64 i = bis_sf_anzahl(&prog->bibliotheken); i < bis_sf_anzahl(&modul->bibliotheken); ++i)
    {
        bis_sf_hinzufügen(speicher, &prog->bibliotheken, bis_sf_wert(&modul->bibliotheken, i));
    }
    for (n64 i = bis_sf_anzahl(&prog->routinen); i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        vm_routine_übersetzen(speicher, prog, bis_sf_element(&modul->routinen, i));
    }
    return true;
}

static SPF_backend_stelle_t
vm_stelle_befehl(const SPF_vm_programm_t* prog, g32 pc)
{
    SPF_backend_stelle_t erg = {0};
    if (prog->modul == NULL || (n64)pc >= bis_sf_anzahl(&prog->orte))
    {
        return erg;
    }
    SPF_ir_ort_t ort = bis_sf_wert(&prog->orte, (n64)pc);
    if (ort.quelle > 0)
    {
        // Ohne den Zwischenspeicher der Quelle: mehrere Fäden können zugleich scheitern
        const SPF_ir_quelle_t* quelle = bis_sf_element(&prog->modul->quellen, (n64)ort.quelle - 1);
        SPF_quelle_position_t pos = spf_quelle_position_aus_text(quelle->inhalt, ort.versatz);
        erg = (SPF_backend_stelle_t){ .datei = quelle->name, .zeile = pos.zeile, .spalte = pos.spalte_utf8 };
    }
    return erg;
}

// Quellstelle des Befehls, den `rahmen` gerade ausführt
static SPF_backend_stelle_t
vm_stelle(const SPF_vm_programm_t* prog, const SPF_vm_rahmen_t* rahmen)
{
    const SPF_vm_routine_t* r = bis_sf_element(&prog->routinen, (n64)rahmen->routine_id);
    return vm_stelle_befehl(prog, rahmen->pc > r->code_start ? rahmen->pc - 1 : r->code_start);
}

// Rufstelle des Befehls, den `rahmen` gerade ausführt, 0: keine
static g32
vm_rufstelle(const SPF_vm_programm_t* prog, const SPF_vm_rahmen_t* rahmen)
{
    g32 pc = rahmen->pc - 1;
    n64 unten = 0;
    n64 oben = bis_sf_anzahl(&prog->rufstellen);
    while (unten < oben)
    {
        n64 mitte = (unten + oben) / 2;
        SPF_vm_rufort_t ruf = bis_sf_wert(&prog->rufstellen, mitte);
        if (ruf.pc == pc)
        {
            return ruf.rufstelle;
        }
        if (ruf.pc < pc) unten = mitte + 1;
        else oben = mitte;
    }
    return 0;
}

// Die Meldung eines Laufzeitfehlers für den Anwender
void
spf_vm_fehler_ausgeben(BIS_text_t text, SPF_backend_stelle_t stelle, FILE* ausgabe)
{
    fprintf(ausgabe, "Laufzeitfehler: %.*s\n", (int)text.größe, text.daten != NULL ? text.daten : "");
    if (stelle.zeile > 0)
    {
        fprintf(ausgabe, "  bei %.*s:%d:%d\n", (int)stelle.datei.größe, stelle.datei.daten, stelle.zeile, stelle.spalte);
    }
}

// --- Callbacks: C ruft SSS (k/ffi.md 5.5) ---
// Vor jedem fremden Aufruf merkt sich der Faden, ab wo der Interpreter erneut betreten werden darf: hinter dem
// Registerstapel und dem Rahmenstapel des Aufrufers, mit der umgebung des Aufrufers. Ein Callback aus einem Faden
// ohne diesen Kontext (ein fremder Faden) beendet das Programm.
static _Thread_local vm_rückruf_kontext_t* vm_rückruf_kontext = NULL;

// Nie einbetten: Der Übersetzer merkt sich sonst die Adresse über einen Aufruf hinweg, und danach läuft eine Faser
// vielleicht auf einem anderen Faden (k/fibers.md, 9.1)
__attribute__((noinline)) static vm_rückruf_kontext_t*
vm_rückruf_kontext_lesen(void)
{
    vm_rückruf_kontext_t* erg = vm_rückruf_kontext;
    __asm__ volatile("" : "+r"(erg) : : "memory");
    return erg;
}

__attribute__((noinline)) static void
vm_rückruf_kontext_setzen(vm_rückruf_kontext_t* kontext)
{
    vm_rückruf_kontext = kontext;
    __asm__ volatile("" : : : "memory");
}

static void vm_faden_im_fremden(SPF_vm_faden_t* faden, g32 wert);
static w32 vm_faden_abgebrochen(const SPF_vm_faden_t* faden);

// Der Lauf ist zu Ende, aber die C-Rahmen darunter lassen sich nicht verlassen: Der Faden bleibt für immer stehen,
// `vm_lauf_abschließen` gibt ihn auf
static void
vm_rückruf_stehenbleiben(SPF_vm_faden_t* faden)
{
    vm_faden_im_fremden(faden, 1);
    for (;;)
    {
        bis_bs_schlafen_ms(1000);
    }
}

static SPF_backend_ergebnis_t vm_routine_ausführen_kern(
    BIS_speicher_t* speicher, SPF_vm_programm_t* prog, g32 start_routine_id, n8* mem, n64 mem_größe,
    n64* sp_zgr, n64 standard_umgebung_adr, SPF_vm_wert_t* reg_stapel, SPF_vm_rahmen_t* rahmen_stapel,
    n64 max_schritte, n64* schritte_zgr, SPF_backend_optionen_t* opt,
    SPF_vm_faden_t* faden, SPF_vm_bereiche_t* bereiche, const SPF_vm_wert_t* argumente, g32 argument_anzahl,
    g32 reg_kapazität, g32 rahmen_kapazität, SPF_vm_halt_t* halt);

// Ein Fehler im Callback kann nicht durch die C-Rahmen zurück: das Programm endet mit der Meldung
static void
vm_rückruf_beenden(BIS_text_t text, SPF_backend_stelle_t stelle, FILE* ausgabe)
{
    if (ausgabe != NULL)
    {
        fflush(ausgabe);
    }
    spf_vm_fehler_ausgeben(text, stelle, stderr);
    fflush(stderr);
    exit(1);
}

// Der Einstieg aus vm_fremd.c ruft hier hinein, wenn C den Callback auf die Routine `routine_id` ruft
static void
vm_rückruf_innen(void* prog_v, g32 routine_id, SPF_fremd_rückruf_args_t* a)
{
    vm_rückruf_kontext_t* k = vm_rückruf_kontext_lesen();
    if (k == NULL)
    {
        vm_rückruf_beenden(
            bis_text("Callback aus einem Faden, der kein SSS ausführt (Callbacks aus fremden Fäden werden noch nicht unterstützt)"),
            (SPF_backend_stelle_t){0}, NULL);
    }

    vm_faden_im_fremden(k->faden, 0);
    if (vm_faden_abgebrochen(k->faden))
    {
        vm_rückruf_stehenbleiben(k->faden);
    }

    SPF_vm_programm_t* prog = prog_v;
    SPF_vm_routine_t* r = bis_sf_element(&prog->routinen, (n64)routine_id);
    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;
    // Mehr Parameter lehnt der Senker ab
    g32 anzahl = r->parameter_anzahl < SPF_FREMD_RÜCKRUF_MAX_PARAMETER ? r->parameter_anzahl : SPF_FREMD_RÜCKRUF_MAX_PARAMETER;
    SPF_vm_wert_t werte[SPF_FREMD_RÜCKRUF_MAX_PARAMETER];
    memset(werte, 0, sizeof(werte));
    g32 ganz_max = win ? 4 : 6;
    g32 gleit_max = win ? 4 : 8;
    g32 ganz_n = 0;
    g32 gleit_n = 0;
    g32 stapel_n = 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_ir_typ_e typ = r->parameter_typen != NULL ? r->parameter_typen[i] : SPF_IR_TYP_G64;
        if (spf_ir_typ_ist_dezimal(typ))
        {
            g32 idx = win ? i : gleit_n;
            gleit_n += 1;
            n64 roh = idx < gleit_max ? a->gleit[idx] : a->stapel[stapel_n++];
            if (typ == SPF_IR_TYP_D32)
            {
                d32 kurz = 0.0f;
                memcpy(&kurz, &roh, sizeof(kurz));
                werte[i].d = (d64)kurz;
            }
            else
            {
                memcpy(&werte[i].d, &roh, sizeof(werte[i].d));
            }
        }
        else
        {
            g32 idx = win ? i : ganz_n;
            ganz_n += 1;
            const n64* platz = idx < ganz_max ? &a->ganz[idx] : &a->stapel[stapel_n++];
            if ((r->parameter_nischen >> i & 1U) != 0)
            {
                werte[i].n = (n64)(uintptr_t)platz;
                continue;
            }
            SPF_vm_wert_t roh = { .n = *platz };
            werte[i] = vm_wert_wandeln(roh, SPF_IR_TYP_N64, typ); // schmale Typen kanonisch
        }
    }

    SPF_backend_optionen_t opt = *k->opt;
    opt.ergebnis_bytes = 0;
    SPF_backend_ergebnis_t erg = vm_routine_ausführen_kern(
        k->speicher, prog, routine_id, k->mem, k->mem_größe, k->sp_zgr, k->umgebung_adr,
        k->reg_stapel, k->rahmen_stapel, k->max_schritte, k->schritte_zgr, &opt, k->faden, k->bereiche,
        werte, anzahl, k->reg_kapazität, k->rahmen_kapazität, NULL);
    if (!erg.erfolgreich && vm_faden_abgebrochen(k->faden))
    {
        vm_rückruf_stehenbleiben(k->faden);
    }
    if (!erg.erfolgreich && (k->opt->inspektion == NULL || !k->opt->inspektion->verschachtelt))
    {
        vm_rückruf_beenden(erg.fehler_text, erg.fehler_stelle, k->opt->ausgabe);
    }

    a->erg_ganz = 0;
    a->erg_gleit = 0;
    if (r->rückgabe_typ == SPF_IR_TYP_D32)
    {
        d32 kurz = (d32)erg.rückgabe_dezimal;
        memcpy(&a->erg_gleit, &kurz, sizeof(kurz));
    }
    else if (r->rückgabe_typ == SPF_IR_TYP_D64)
    {
        memcpy(&a->erg_gleit, &erg.rückgabe_dezimal, sizeof(a->erg_gleit));
    }
    else if (r->rückgabe_typ != SPF_IR_TYP_EINHEIT)
    {
        a->erg_ganz = (n64)erg.rückgabe_ganz;
        if (r->rückgabe_ist_nische && a->erg_ganz != 0)
        {
            memcpy(&a->erg_ganz, (const void*)(uintptr_t)a->erg_ganz, sizeof(a->erg_ganz));
        }
    }
    vm_faden_im_fremden(k->faden, 1); // zurück in C
}

static SPF_backend_ergebnis_t vm_routine_ausführen_intern(
    BIS_speicher_t* speicher, SPF_vm_programm_t* prog, g32 start_routine_id, n8* mem, n64 mem_größe,
    n64* sp_zgr, n64 standard_umgebung_adr, SPF_vm_wert_t* reg_stapel, SPF_vm_rahmen_t* rahmen_stapel,
    n64 max_schritte, n64* schritte_zgr, SPF_backend_optionen_t* opt,
    SPF_vm_faden_t* faden, const SPF_vm_wert_t* argument);

// --- Rufe in den Ersteller (Werkbank) ---
// Texte, die zur Laufzeit entstehen, liegen hinter den globalen Daten und bleiben bis zum Ende des Laufs gültig
#define SPF_VM_TEXTBEREICH_GRÖSSE (1024 * 1024)
#define SPF_VM_CODEBEREICH_GRÖSSE (8 * 1024 * 1024)

// So viel braucht das Programm davon
static n64
vm_text_bereich(SPF_vm_programm_t* prog)
{
    n64 erg = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&prog->befehle) && erg < SPF_VM_CODEBEREICH_GRÖSSE; ++i)
    {
        const SPF_vm_befehl_t* b = bis_sf_element(&prog->befehle, i);
        if (b->op == SPF_IR_OP_WERKBANK)
        {
            w32 ist_code = b->imm_ganz == SPF_WERKBANK_CODE_BAUEN || b->imm_ganz == SPF_WERKBANK_CODE_KNOTEN ||
                b->imm_ganz == SPF_WERKBANK_SYMBOL_RUMPF;
            erg = ist_code ? SPF_VM_CODEBEREICH_GRÖSSE : SPF_VM_TEXTBEREICH_GRÖSSE;
        }
    }
    return erg;
}

// Dort enden die Texte; dahinter liegen die Verbunde von Code (spf/vm_code.c)
static n64
vm_text_grenze(const n8* mem, n64 bereich, n64 bereich_größe)
{
    n64 zähler = bereich + bereich_größe - 8;
    n64 verbunde = 0;
    memcpy(&verbunde, mem + zähler, 8);
    return zähler - verbunde;
}

typedef struct
{
    vm_rückruf_kontext_t kontext; // Stand, hinter dem der Interpreter erneut betreten wird
    n64* text_ende;               // erster freier Platz im Textbereich
} vm_sicht_t;

static BIS_text_t
vm_sicht_text_lesen(SPF_vm_sicht_t* sicht, n64 wert)
{
    vm_sicht_t* v = sicht->vm;
    const char* daten = NULL;
    n64 länge = 0;
    // Wie in vm_routine_ausführen_kern: mit fremdem Code liegen Texte auch außerhalb des VM-Speichers
    n64 grenze = v->kontext.opt->fremd != NULL ? SPF_VM_OHNE_GRENZE : v->kontext.mem_größe;
    if (!vm_text_lesen(v->kontext.mem, grenze, v->kontext.bereiche, wert, &daten, &länge) || länge == 0 || länge > 0x7FFFFFFF)
    {
        return bis_text("");
    }
    return (BIS_text_t){ .daten = (char*)daten, .größe = (g32)länge, .länge = (g32)länge };
}

static w32
vm_sicht_bereich_anfordern(
    SPF_vm_sicht_t* sicht, n64 eigentümer, n64 größe, n64 ausrichtung, n8** host_zgr, n64* vm_adr)
{
    vm_sicht_t* v = sicht->vm;
    SPF_vm_bereiche_t* bereiche = v->kontext.bereiche;
    if (bereiche == NULL || bereiche->speicher == NULL)
    {
        return false;
    }
    if (ausrichtung < 1)
    {
        ausrichtung = 1;
    }
    if (größe == 0)
    {
        größe = 1;
    }
    // Im letzten aktiven Block dieser Werkbank Platz suchen
    for (n64 i = bis_sf_anzahl(&bereiche->blöcke); i > 0; --i)
    {
        SPF_vm_bereich_t* b = bis_sf_element(&bereiche->blöcke, i - 1);
        if (b->aktiv && b->eigentümer == eigentümer)
        {
            n64 start = vm_ausrichten(b->benutzt, ausrichtung);
            if (start + größe <= b->größe)
            {
                b->benutzt = start + größe;
                *host_zgr = b->daten + start;
                *vm_adr = (n64)(uintptr_t)(b->daten + start);
                return true;
            }
            break;
        }
    }
    n64 block_größe = größe + ausrichtung;
    if (block_größe < 65536ULL)
    {
        block_größe = 65536ULL;
    }
    n8* roh = (n8*)bereiche->speicher->Anfordern(bereiche->speicher, (g64)(block_größe + 16));
    if (roh == NULL)
    {
        return false;
    }
    n8* daten = roh + (16 - (uintptr_t)roh % 16) % 16;
    memset(daten, 0, (size_t)block_größe);
    SPF_vm_bereich_t neu = {
        .daten = daten,
        .größe = block_größe,
        .benutzt = größe,
        .eigentümer = eigentümer,
        .aktiv = true,
    };
    bis_sf_hinzufügen(bereiche->speicher, &bereiche->blöcke, neu);
    *host_zgr = daten;
    *vm_adr = (n64)(uintptr_t)daten;
    return true;
}

static void
vm_sicht_bereich_freigeben(SPF_vm_sicht_t* sicht, n64 eigentümer)
{
    vm_sicht_t* v = sicht->vm;
    SPF_vm_bereiche_t* bereiche = v->kontext.bereiche;
    if (bereiche == NULL || bereiche->speicher == NULL)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&bereiche->blöcke); ++i)
    {
        SPF_vm_bereich_t* b = bis_sf_element(&bereiche->blöcke, i);
        if (b->eigentümer == eigentümer && b->aktiv)
        {
            b->aktiv = false;
            bereiche->hat_zerstörte = true;
        }
    }
}

// Legt Verbund und Bytes im Textbereich ab: { daten; länge; Bytes; 0 }, gleiche Texte nur einmal
static w32
vm_sicht_text_anlegen(SPF_vm_sicht_t* sicht, BIS_text_t text, n64* wert)
{
    vm_sicht_t* v = sicht->vm;
    SPF_vm_programm_t* prog = v->kontext.prog;
    n8* mem = v->kontext.mem;
    if (text.größe <= 0 || text.daten == NULL)
    {
        *wert = vm_adresse(mem, prog->text_verbunde); // Nummer 0 im Pool ist der leere Text
        return true;
    }
    // Ein Bau liefert viele gleiche Namen
    if (prog->bereich_texte == NULL)
    {
        prog->bereich_texte = bis_tabelle_erstellen(v->kontext.speicher);
        bis_tabelle_init(v->kontext.speicher, prog->bereich_texte, 256);
    }
    void* gefunden = bis_tabelle_suchen(prog->bereich_texte, text);
    if (gefunden != NULL)
    {
        *wert = vm_adresse(mem, (n64)(uintptr_t)gefunden);
        return true;
    }
    n64 länge = (n64)text.größe;
    n64 versatz = vm_ausrichten(*v->text_ende, 8);
    // Jedes Mal neu: Ein Rückruf kann inzwischen Code oder dessen Knoten angelegt haben
    n64 grenze = prog->text_bereich > 0 ? vm_text_grenze(mem, prog->globale_bytes, prog->text_bereich)
                                        : prog->globale_bytes + SPF_VM_TEXTBEREICH_GRÖSSE;
    if (versatz + 16 + länge + 1 > grenze)
    {
        return false;
    }
    n64 kopf[2] = { vm_adresse(mem, versatz + 16), länge };
    memcpy(mem + versatz, kopf, sizeof(kopf));
    memcpy(mem + versatz + 16, text.daten, (size_t)länge);
    mem[versatz + 16 + länge] = 0;
    *v->text_ende = versatz + 16 + länge + 1;
    *wert = vm_adresse(mem, versatz);
    BIS_text_t neu = { .daten = (char*)(mem + versatz + 16), .größe = (g64)länge };
    bis_tabelle_setzen(v->kontext.speicher, prog->bereich_texte, neu, (void*)(uintptr_t)versatz);
    return true;
}

static w32
vm_sicht_rufen(
    SPF_vm_sicht_t* sicht, n64 routinenwert, const n64* argumente, g32 anzahl, n64* ergebnis, BIS_text_t* fehler)
{
    vm_sicht_t* v = sicht->vm;
    vm_rückruf_kontext_t* k = &v->kontext;
    g64 id = (g64)(routinenwert & ~SPF_VM_ROUTINENWERT);
    if ((routinenwert & SPF_VM_ROUTINENWERT) == 0 || id < 0 || id >= (g64)bis_sf_anzahl(&k->prog->routinen))
    {
        *fehler = bis_text("VM: Aufruf eines leeren Routinenwerts");
        return false;
    }
    SPF_vm_wert_t werte[2];
    memset(werte, 0, sizeof(werte));
    for (g32 i = 0; i < anzahl && i < 2; ++i)
    {
        werte[i].n = argumente[i];
    }
    SPF_backend_optionen_t opt = *k->opt;
    opt.ergebnis_bytes = 0;
    SPF_backend_ergebnis_t erg = vm_routine_ausführen_kern(
        k->speicher, k->prog, (g32)id, k->mem, k->mem_größe, k->sp_zgr, k->umgebung_adr,
        k->reg_stapel, k->rahmen_stapel, k->max_schritte, k->schritte_zgr, &opt, k->faden, k->bereiche,
        werte, anzahl < 2 ? anzahl : 2, k->reg_kapazität, k->rahmen_kapazität, NULL);
    if (!erg.erfolgreich)
    {
        *fehler = erg.fehler_text;
        return false;
    }
    if (ergebnis != NULL)
    {
        *ergebnis = (n64)erg.rückgabe_ganz;
    }
    return true;
}

// Befehle auf ganzen Speicherblöcken und Mathematik, für Interpreter und JIT: NULL oder die Fehlermeldung
static const char*
vm_block_befehl(
    const SPF_vm_programm_t* prog, n8* mem, n64 prüf_größe, const SPF_vm_bereiche_t* bereiche,
    const SPF_vm_befehl_t* bef, SPF_vm_wert_t* regs)
{
    switch (bef->op)
    {
        case SPF_IR_OP_NULLEN:
        {
            n64 größe = bef->imm_ganz > 0 ? (n64)bef->imm_ganz : 0;
            n8* ziel_p = vm_bereich(mem, prüf_größe, bereiche, regs[bef->a].n, größe);
            if (größe > 0 && ziel_p == NULL)
            {
                return "VM: Ungültiger Speicherzugriff beim Nullen";
            }
            if (größe > 0)
            {
                memset(ziel_p, 0, (size_t)größe);
            }
        } break;

        case SPF_IR_OP_KOPIEREN:
        {
            n64 ziel_adr = regs[bef->a].n;
            n64 quell_adr = regs[bef->b].n;
            n64 größe = bef->imm_ganz > 0 ? (n64)bef->imm_ganz : 0;
            n8* ziel_p = vm_bereich(mem, prüf_größe, bereiche, ziel_adr, größe);
            n8* quell_p = vm_bereich(mem, prüf_größe, bereiche, quell_adr, größe);
            if (größe > 0 && (ziel_p == NULL || quell_p == NULL))
            {
                return "VM: Ungültiger Speicherzugriff beim Kopieren";
            }
            if (größe > 0)
            {
                memmove(ziel_p, quell_p, (size_t)größe);
            }
        } break;

        case SPF_IR_OP_SPEICHER_KOPIEREN:
        {
            n64 ziel_adr = regs[bef->a].n;
            n64 quell_adr = regs[bef->b].n;
            g32 anz_reg = bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start);
            n64 größe = regs[anz_reg].n;
            if (größe > 0)
            {
                n8* ziel_p = vm_bereich(mem, prüf_größe, bereiche, ziel_adr, größe);
                n8* quell_p = vm_bereich(mem, prüf_größe, bereiche, quell_adr, größe);
                if (ziel_p == NULL || quell_p == NULL)
                {
                    return "VM: Ungültiger Speicherzugriff bei SpeicherKopieren";
                }
                memmove(ziel_p, quell_p, (size_t)größe);
            }
        } break;

        case SPF_IR_OP_SPEICHER_SETZEN:
        {
            n64 ziel_adr = regs[bef->a].n;
            int wert = (int)(regs[bef->b].n & 0xFF);
            g32 anz_reg = bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start);
            n64 größe = regs[anz_reg].n;
            if (größe > 0)
            {
                n8* ziel_p = vm_bereich(mem, prüf_größe, bereiche, ziel_adr, größe);
                if (ziel_p == NULL)
                {
                    return "VM: Ungültiger Speicherzugriff bei SpeicherSetzen";
                }
                memset(ziel_p, wert, (size_t)größe);
            }
        } break;

        case SPF_IR_OP_MATHE:
        {
            d64 y = bef->b == SPF_IR_WERT_UNGÜLTIG ? 0.0 : regs[bef->b].d;
            d64 wert = vm_mathe((SPF_mathe_e)bef->imm_ganz, regs[bef->a].d, y);
            regs[bef->ziel].d = bef->typ == SPF_IR_TYP_D32 ? (d64)(d32)wert : wert;
        } break;

        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        {
            n64 a_adr = regs[bef->a].n;
            n64 b_adr = regs[bef->b].n;
            g32 anz_reg = bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start);
            n64 größe = regs[anz_reg].n;
            g64 vgl_erg = 0;
            if (größe > 0)
            {
                n8* a_p = vm_bereich(mem, prüf_größe, bereiche, a_adr, größe);
                n8* b_p = vm_bereich(mem, prüf_größe, bereiche, b_adr, größe);
                if (a_p == NULL || b_p == NULL)
                {
                    return "VM: Ungültiger Speicherzugriff bei SpeicherVergleichen";
                }
                int r_vgl = memcmp(a_p, b_p, (size_t)größe);
                vgl_erg = r_vgl < 0 ? -1 : (r_vgl > 0 ? 1 : 0);
            }
            regs[bef->ziel].g = vgl_erg;
        } break;

        case SPF_IR_OP_TEXT_VERGLEICHEN:
        {
            const char* a_daten = NULL;
            const char* b_daten = NULL;
            n64 a_länge = 0, b_länge = 0;
            if (!vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->a].n, &a_daten, &a_länge) ||
                !vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->b].n, &b_daten, &b_länge))
            {
                return "VM: Ungültiger Speicherzugriff beim Textvergleich";
            }
            n64 gemeinsam = a_länge < b_länge ? a_länge : b_länge;
            int v = gemeinsam > 0 ? memcmp(a_daten, b_daten, (size_t)gemeinsam) : 0;
            regs[bef->ziel].g = v != 0 ? (v < 0 ? -1 : 1) : (a_länge > b_länge) - (a_länge < b_länge);
        } break;

        default:
            return "VM: Unbekannter Bytecode-Befehl";
    }
    return NULL;
}

#include "spf/vm_code.c"
#include "spf/vm_jit.c"
#include "spf/vm_profil.c"
#include "spf/vm_faden.c"

static void
vm_ausgabe_schreiben_faden(
    BIS_speicher_t* speicher,
    SPF_backend_optionen_t* opt,
    SPF_vm_faden_t* faden,
    const char* text,
    size_t länge)
{
    if (länge == 0)
    {
        return;
    }
    if (faden != NULL)
    {
        bis_bs_sperre_sperren(&faden->lauf->sperre);
        if (!vm_lauf_abgebrochen(faden->lauf))
        {
            vm_ausgabe_schreiben(speicher, opt, text, länge);
        }
        bis_bs_sperre_entsperren(&faden->lauf->sperre);
        return;
    }
    vm_ausgabe_schreiben(speicher, opt, text, länge);
}

void
spf_vm_dezimal_text(char* b, d64 w, w32 einfach)
{
    if (w != w)
    {
        strcpy(b, "NaN");
        return;
    }
    if (w - w != 0)
    {
        strcpy(b, w > 0 ? "inf" : "-inf");
        return;
    }
    uint64_t bits = 0;
    memcpy(&bits, &w, 8);
    int vorzeichen = (int)(bits >> 63);
    double aw = vorzeichen ? -w : w;
    if (aw == 0.0)
    {
        strcpy(b, vorzeichen ? "-0,0" : "0,0");
        return;
    }
    char e[48], z[24];
    for (int genau = 0; genau < 17; ++genau)
    {
        snprintf(e, sizeof(e), "%.*e", genau, aw);
        double d = strtod(e, NULL);
        if (einfach ? (float)d == (float)aw : d == aw)
        {
            break;
        }
    }
    const char* q = e;
    int k = 0;
    for (; *q != '\0' && *q != 'e' && *q != 'E'; ++q)
    {
        if (*q != '.')
        {
            z[k++] = *q;
        }
    }
    int x = (*q == 'e' || *q == 'E') ? atoi(q + 1) : 0;
    while (k > 1 && z[k - 1] == '0')
    {
        --k;
    }
    int m = 0;
    if (vorzeichen)
    {
        b[m++] = '-';
    }
    if (x >= 20 || x < -6)
    {
        b[m++] = z[0];
        b[m++] = ',';
        if (k > 1)
        {
            for (int i = 1; i < k; ++i)
            {
                b[m++] = z[i];
            }
        }
        else
        {
            b[m++] = '0';
        }
        snprintf(b + m, 24, "e%d", x);
        return;
    }
    if (x < 0)
    {
        b[m++] = '0';
        b[m++] = ',';
        for (int i = 0; i < -x - 1; ++i)
        {
            b[m++] = '0';
        }
        for (int i = 0; i < k; ++i)
        {
            b[m++] = z[i];
        }
    }
    else
    {
        for (int i = 0; i <= x; ++i)
        {
            b[m++] = i < k ? z[i] : '0';
        }
        b[m++] = ',';
        if (k > x + 1)
        {
            for (int i = x + 1; i < k; ++i)
            {
                b[m++] = z[i];
            }
        }
        else
        {
            b[m++] = '0';
        }
    }
    b[m] = '\0';
}

static void
vm_ausgabe_text_debug(
    BIS_speicher_t* speicher,
    SPF_backend_optionen_t* opt,
    SPF_vm_faden_t* faden,
    const char* daten,
    size_t länge)
{
    vm_ausgabe_schreiben_faden(speicher, opt, faden, "\xC2\xBB", 2);
    size_t start = 0;
    for (size_t i = 0; i < länge; ++i)
    {
        const char* ersatz = NULL;
        switch (daten[i])
        {
            case '\n': ersatz = "\\n"; break;
            case '\r': ersatz = "\\r"; break;
            case '\t': ersatz = "\\t"; break;
            case '\0': ersatz = "\\0"; break;
            case '\\': ersatz = "\\\\"; break;
            default: break;
        }
        if (ersatz != NULL)
        {
            if (i > start)
            {
                vm_ausgabe_schreiben_faden(speicher, opt, faden, daten + start, i - start);
            }
            vm_ausgabe_schreiben_faden(speicher, opt, faden, ersatz, 2);
            start = i + 1;
        }
    }
    if (länge > start)
    {
        vm_ausgabe_schreiben_faden(speicher, opt, faden, daten + start, länge - start);
    }
    vm_ausgabe_schreiben_faden(speicher, opt, faden, "\xC2\xAB", 2);
}

// Argumente nach den Typen der C-Signatur in Bitmuster wandeln, rufen, Ergebnis zurückwandeln
static w32
vm_fremd_ausführen(
    SPF_vm_programm_t* prog,
    SPF_vm_routine_t* ziel,
    const SPF_vm_befehl_t* bef,
    const SPF_vm_wert_t* regs,
    SPF_backend_optionen_t* opt,
    SPF_vm_wert_t* ergebnis,
    BIS_text_t* meldung,
    SPF_vm_faden_t* faden,
    w32* anhalten)
{
    if (opt->fremd == NULL)
    {
        *meldung = bis_text("VM: Fremder Code ist hier nicht erlaubt (nativ bauen mit --backend x64)");
        return false;
    }
    if ((!ziel->ist_c_zeiger &&
         (ziel->fremd_bibliothek < 0 || (n64)ziel->fremd_bibliothek >= bis_sf_anzahl(&prog->bibliotheken))) ||
        (ziel->ist_c_variadisch ? bef->arg_anzahl < ziel->parameter_anzahl
                                : bef->arg_anzahl != ziel->parameter_anzahl + (ziel->rückgabe_anzahl > 0 ? 1 : 0)))
    {
        *meldung = bis_text("VM: Fremde Routine ohne gültige Bibliothek oder Signatur");
        return false;
    }
    void* adresse = NULL;
    if (ziel->ist_c_zeiger)
    {
        adresse = (void*)(uintptr_t)regs[bef->a].n;
        if (adresse == NULL)
        {
            *meldung = bis_text("VM: Aufruf über einen C-Funktionszeiger, der null ist");
            return false;
        }
    }
    else
    {
        SPF_ir_bibliothek_t bibliothek = bis_sf_wert(&prog->bibliotheken, (n64)ziel->fremd_bibliothek);
        if (faden != NULL)
        {
            bis_bs_sperre_sperren(&faden->lauf->sperre); // lädt Bibliotheken beim ersten Mal
        }
        adresse = spf_fremd_symbol(opt->fremd, &bibliothek, ziel->fremd_symbol, meldung);
        if (faden != NULL)
        {
            bis_bs_sperre_entsperren(&faden->lauf->sperre);
        }
        if (adresse == NULL)
        {
            return false;
        }
    }

    // Mit Schablone in Registern ist das letzte Argument der Puffer für die Ergebnisregister; es geht nicht an C
    g32 anzahl = bef->arg_anzahl - (ziel->rückgabe_anzahl > 0 ? 1 : 0);
    if (anzahl > SPF_FREMD_MAX_ARGUMENTE)
    {
        *meldung = bis_text("VM: Zu viele Argumente für einen fremden Aufruf");
        return false;
    }
    n64 werte[SPF_FREMD_MAX_ARGUMENTE];
    n8 ist_gleit[SPF_FREMD_MAX_ARGUMENTE];
    n8 zwang[SPF_FREMD_MAX_ARGUMENTE];
    for (g32 k = 0; k < anzahl; ++k)
    {
        SPF_vm_wert_t wert = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)(bef->arg_start + k))];
        // Feste Parameter haben ihren Typ in der Signatur; variable Argumente den IR-Typ ihres Werts (schon promotet)
        SPF_ir_typ_e typ = k < ziel->parameter_anzahl
            ? ziel->parameter_typen[k]
            : bis_sf_wert(&prog->aufruf_argument_typen, (n64)(bef->arg_start + k));
        ist_gleit[k] = spf_ir_typ_ist_dezimal(typ) ? 1 : 0;
        zwang[k] = ziel->parameter_stapel != NULL && k < ziel->parameter_anzahl ? ziel->parameter_stapel[k] : 0;
        werte[k] = wert.n;
        if (typ == SPF_IR_TYP_D32)
        {
            d32 kurz = (d32)wert.d;
            werte[k] = 0;
            memcpy(&werte[k], &kurz, sizeof(kurz));
        }
        else if (typ == SPF_IR_TYP_D64)
        {
            memcpy(&werte[k], &wert.d, sizeof(wert.d));
        }
    }

    // Ausgaben vor und nach dem Aufruf sollen in der richtigen Reihenfolge erscheinen
    if (opt->ausgabe != NULL)
    {
        fflush(opt->ausgabe);
    }
    SPF_fremd_ergebnis_t reg = {0};
    n64 ganz = 0;
    n64 gleit = 0;
    SPF_ir_typ_e rückgabe = ziel->rückgabe_typ;
    SPF_vm_rennen_t* rennen = faden != NULL && !ziel->ist_c_zeiger ? faden->lauf->rennen : NULL;
    vm_rennen_vor_fremd(rennen, vm_faden_renn_platz(faden), ziel->fremd_symbol, werte, anzahl);
    vm_faden_im_fremden(faden, 1);
    w32 gerufen = spf_fremd_aufrufen(opt->fremd, adresse, werte, ist_gleit, zwang, anzahl, &reg, meldung);
    vm_faden_im_fremden(faden, 0);
    if (!gerufen)
    {
        return false;
    }
    if (reg.anhalten)
    {
        *anhalten = true; // das Ergebnis reicht `spf_vm_fortsetzen` nach
        return true;
    }
    ganz = reg.ganz;
    gleit = reg.gleit;
    // Während des Aufrufs kann der Lauf abgebrochen und dieser Faden aufgegeben worden sein
    if (faden != NULL && vm_lauf_abgebrochen(faden->lauf))
    {
        return false;
    }
    vm_rennen_nach_fremd(rennen, vm_faden_renn_platz(faden), ziel->fremd_symbol, werte, anzahl, ganz);
    if (rennen_prüft(rennen) && ziel->liefert_fehlerstelle)
    {
        // `errno` teilen sich alle Fasern, die nacheinander auf diesem Faden laufen, und jede fragt vorher nach der Adresse
        vm_rennen_vergessen(rennen, ganz, sizeof(int));
    }

    if (ziel->rückgabe_anzahl > 0)
    {
        // Schablone in Registern: RAX/RDX und XMM0/XMM1 nach Klassen in den Puffer (Host-Adresse, Werte der VM)
        n8* puffer = (n8*)(uintptr_t)regs[bis_sf_wert(&prog->aufruf_argumente, (n64)(bef->arg_start + anzahl))].n;
        if (puffer == NULL)
        {
            *meldung = bis_text("VM: Ergebnispuffer für eine fremde Schablone fehlt");
            return false;
        }
        g32 ganz_n = 0;
        g32 gleit_n = 0;
        for (g32 i = 0; i < ziel->rückgabe_anzahl && i < 2; ++i)
        {
            n64 roh;
            if (ziel->rückgabe_klassen[i] == 2)
            {
                roh = gleit_n == 0 ? reg.gleit : reg.gleit2;
                gleit_n += 1;
            }
            else
            {
                roh = ganz_n == 0 ? reg.ganz : reg.ganz2;
                ganz_n += 1;
            }
            memcpy(puffer + 8 * i, &roh, sizeof(roh));
        }
    }

    if (rückgabe == SPF_IR_TYP_D32)
    {
        d32 kurz = 0.0f;
        memcpy(&kurz, &gleit, sizeof(kurz));
        ergebnis->d = (d64)kurz;
    }
    else if (rückgabe == SPF_IR_TYP_D64)
    {
        memcpy(&ergebnis->d, &gleit, sizeof(ergebnis->d));
    }
    else if (rückgabe != SPF_IR_TYP_EINHEIT)
    {
        // C füllt bei schmalen Typen nur den unteren Teil des Registers
        SPF_vm_wert_t roh = { .n = ganz };
        *ergebnis = vm_wert_wandeln(roh, SPF_IR_TYP_N64, rückgabe);
    }
    return true;
}

#define SPF_VM_MELDUNG_FASER_STAPEL "VM: Kein Speicher für den Stapel einer Faser"

static n32
vm_nanos_in_ms(g64 nanos)
{
    n64 ms = ((n64)nanos + 999999ULL) / 1000000ULL;
    return ms > INT32_MAX ? INT32_MAX : (n32)ms;
}

// Wo der Zugriff des laufenden Befehls steht. Atomare Operationen stehen im Rumpf einer Routine mit `#eingebaut`. Der hat keinen
// Quelltext, also zählt, wo sie gerufen wird; eingebettet trägt der Befehl diesen Ort schon selbst.
static g32
vm_rennen_atomar_pc(const SPF_vm_rennen_t* r, const SPF_vm_rahmen_t* rahmen, g32 tiefe)
{
    g32 pc = rahmen->pc - 1;
    return tiefe > 0 && rennen_ort(r, pc).quelle == 0 ? rahmen[-1].pc - 1 : pc;
}

// Der Interpreter. `reg_kapazität` und `rahmen_kapazität` sind die Plätze ab `reg_stapel` und `rahmen_stapel`: ein
// Callback betritt ihn erneut hinter dem Stand des Aufrufers, mit mehreren Argumenten. Mit `halt` darf ein
// fremder Aufruf den Lauf anhalten: der Stand steht dann darin, und derselbe Aufruf mit `halt->wartet` macht weiter.
static SPF_backend_ergebnis_t
vm_routine_ausführen_kern(
    BIS_speicher_t* speicher,
    SPF_vm_programm_t* prog,
    g32 start_routine_id,
    n8* mem,
    n64 mem_größe,
    n64* sp_zgr,
    n64 standard_umgebung_adr,
    SPF_vm_wert_t* reg_stapel,
    SPF_vm_rahmen_t* rahmen_stapel,
    n64 max_schritte,
    n64* schritte_zgr,
    SPF_backend_optionen_t* opt,
    SPF_vm_faden_t* faden,
    SPF_vm_bereiche_t* bereiche,
    const SPF_vm_wert_t* argumente,
    g32 argument_anzahl,
    g32 reg_kapazität,
    g32 rahmen_kapazität,
    SPF_vm_halt_t* halt)
{
    SPF_backend_ergebnis_t erg = {0};
    // Ende des eigenen Bereichs für lokale Variablen
    n64 sp_grenze = faden != NULL ? faden->sp_grenze : mem_größe;

    if (start_routine_id < 0 || (n64)start_routine_id >= bis_sf_anzahl(&prog->routinen))
    {
        erg.erfolgreich = false;
        erg.fehler_text = bis_text("VM: Ungültige Startroutine");
        return erg;
    }

    SPF_vm_routine_t* start_r = bis_sf_element(&prog->routinen, (n64)start_routine_id);
    if (start_r->register_anzahl + argument_anzahl >= reg_kapazität)
    {
        erg.erfolgreich = false;
        erg.fehler_text = bis_text("VM: Register-Stapelüberlauf");
        return erg;
    }
    // Ein Rahmen mehr als gebraucht: Nach dem Maschinencode liest der Interpreter auch den über dem obersten
    if (!vm_faser_reicht(faden, reg_stapel + start_r->register_anzahl + argument_anzahl + 1, rahmen_stapel + 2))
    {
        erg.erfolgreich = false;
        erg.fehler_text = bis_text(SPF_VM_MELDUNG_FASER_STAPEL);
        return erg;
    }

    w32 überlauf_prüfung = (prog->sicherheits_modus == SPF_SICHERHEIT_DEBUG ||
                            prog->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER);

    // Nur gesetzt, wenn fremder Code erlaubt UND von hier aus erreichbar ist
    n64 prüf_größe = opt->fremd != NULL ? SPF_VM_OHNE_GRENZE : mem_größe;

    g32 tiefe = 0;
    g32 parameter = argument_anzahl; // Fadenroutinen bekommen genau einen, Callbacks so viele wie C übergibt
    for (g32 pi = 0; pi < parameter; ++pi)
    {
        reg_stapel[pi] = argumente[pi];
    }
    rahmen_stapel[0] = (SPF_vm_rahmen_t){
        .routine_id = start_routine_id,
        .pc = start_r->code_start,
        .rückgabe_reg = SPF_IR_WERT_UNGÜLTIG,
        .reg_basis = parameter,
        .param_basis = 0,
        .param_anzahl = parameter,
        .sp_vorher = *sp_zgr,
        .umgebung_adr = standard_umgebung_adr,
    };
    g32 nächster_reg_platz = parameter + start_r->register_anzahl;
    erg.rückgabe_typ = start_r->rückgabe_typ;
    g32 panik_grund = 0;

    // Der Maschinencode arbeitet auf denselben Stapeln und kann vor jedem Befehl an den Interpreter abgeben
    SPF_vm_jit_t* jit = opt->jit;
    SPF_vm_jit_zustand_t zustand = {
        .jit = jit,
        .reg_stapel = reg_stapel,
        .reg_ende = reg_stapel + reg_kapazität,
        .rahmen_anfang = rahmen_stapel,
        .rahmen_ende = rahmen_stapel + rahmen_kapazität,
        .sp_grenze = sp_grenze,
        .bereiche = bereiche,
    };
    SPF_vm_wert_t* rückgabe_register = zustand.rückgabe;

    // Rahmen und Befehl, die zuletzt gelaufen sind, für das Profil. Der Rahmen einer beendeten Routine steht noch da
    SPF_vm_profil_faden_t* profil = faden != NULL ? faden->profil : opt->profil_faden;
    g32 letzte_tiefe = 0;
    g32 letzter_pc = start_r->code_start;
    if (profil != NULL)
    {
        zustand.profil_offen = &profil->offen_ns;
        if (rahmen_stapel > profil->anfang && !vm_faden_abgebrochen(faden))
        {
            vm_profil_buchen(profil, rahmen_stapel - 1, rahmen_stapel[-1].pc - 1); // die Zeit in C vor dem Callback
        }
    }
    w32 jit_prüfen = true;     // nach jedem Sprung, Aufruf und Rücksprung
    w32 jit_folgt = false;     // die laufende Routine ist übersetzt: nach jedem Befehl nachsehen
    w32 jit_auslassen = false; // dieser eine Befehl gehört dem Interpreter

    if (halt != NULL && halt->wartet)
    {
        halt->wartet = false;
        rahmen_stapel[0] = halt->erster_rahmen;
        tiefe = halt->tiefe;
        nächster_reg_platz = halt->nächster_reg_platz;
        // Der Aufruf, der angehalten hat, bekommt jetzt sein Ergebnis
        SPF_vm_rahmen_t* rahmen = &rahmen_stapel[tiefe];
        SPF_vm_befehl_t* bef = bis_sf_element(&prog->befehle, (n64)(rahmen->pc - 1));
        rückgabe_register[0] = halt->ergebnis;
        if (bef->ziel != SPF_IR_WERT_UNGÜLTIG)
        {
            reg_stapel[rahmen->reg_basis + bef->ziel] = halt->ergebnis;
        }
    }

    SPF_vm_rennen_t* rennen = faden != NULL ? faden->lauf->rennen : NULL;
    SPF_vm_inspektion_t* inspektion = opt->inspektion;
    SPF_vm_ebene_t ebene;
    vm_rückruf_kontext_t kontext_ebene;
    SPF_backend_optionen_t opt_ebene;
    if (inspektion != NULL)
    {
        ebene = (SPF_vm_ebene_t){
            .darunter = opt->ebene,
            .rahmen_darunter = opt->ebene != NULL ? opt->ebene->rahmen_darunter + opt->ebene->tiefe + 1 : 0,
            .unterste = opt->ebene != NULL ? opt->ebene->unterste : &ebene,
            .faden = faden != NULL ? faden->index : 0,
            .ist_faser = faden != NULL && faden->ist_faser,
            .prog = prog,
            .mem = mem,
            .reg_stapel = reg_stapel,
            .rahmen_stapel = rahmen_stapel,
            .kontext = &kontext_ebene,
        };
        kontext_ebene = (vm_rückruf_kontext_t){
            .speicher = speicher, .prog = prog, .mem = mem, .mem_größe = mem_größe, .sp_zgr = sp_zgr,
            .reg_stapel = reg_stapel, .rahmen_stapel = rahmen_stapel,
            .reg_kapazität = reg_kapazität, .rahmen_kapazität = rahmen_kapazität,
            .max_schritte = max_schritte, .schritte_zgr = schritte_zgr, .opt = &opt_ebene, .faden = faden,
            .bereiche = bereiche, .umgebung_adr = standard_umgebung_adr,
        };
        opt_ebene = *opt; // Callbacks von hier aus sehen diese Ebene
        opt_ebene.ebene = &ebene;
        opt = &opt_ebene;
        inspektion->Betreten(inspektion->kontext, &ebene);
    }

    while (tiefe >= 0)
    {
        if (faden != NULL && vm_lauf_abgebrochen(faden->lauf))
        {
            erg.erfolgreich = false;
            erg.schritte_ausgeführt = *schritte_zgr;
            erg.fehler_text = bis_text("VM: Abgebrochen");
            goto ende;
        }
        if (profil != NULL && vm_profil_offen(profil))
        {
            vm_profil_buchen(profil, &rahmen_stapel[letzte_tiefe], letzter_pc);
        }
        if (faden == NULL ? *schritte_zgr >= max_schritte : faden->kontingent == 0 && !vm_lauf_kontingent(faden))
        {
            erg.erfolgreich = false;
            erg.schritte_ausgeführt = *schritte_zgr;
            erg.fehler_text = bis_text("VM: Maximale Schrittanzahl (Fuel) überschritten");
            goto ende;
        }
        // Nur nach einem Sprung, Aufruf oder Rücksprung. Die Adresse von `errno` gehört dem Faden; bis sie benutzt ist, kommen
        // aber noch der Rücksprung aus ihrer Routine und die Prüfung auf null
        if (faden != NULL && faden->wechsel_fällig && jit_prüfen && faden->zusammengehalten == 0)
        {
            if (faden->sprünge_ohne_wechsel > 0)
            {
                faden->sprünge_ohne_wechsel -= 1;
            }
            else
            {
                faden->wechsel_fällig = false;
                vm_faser_nachgeben(faden);
                continue;
            }
        }

        SPF_vm_rahmen_t* rahmen = &rahmen_stapel[tiefe];
        // Steht ein Wechsel an, bringt der Interpreter die Faser bis zum nächsten Sprung
        if (jit != NULL && (jit_prüfen || jit_folgt) && !jit_auslassen && (faden == NULL || !faden->wechsel_fällig))
        {
            jit_prüfen = false;
            void* code = vm_jit_eintritt(jit, rahmen, &jit_folgt);
            if (code != NULL)
            {
                n64 vorher = faden != NULL ? faden->kontingent : max_schritte - *schritte_zgr;
                zustand.rest = vorher;
                zustand.regs = reg_stapel + rahmen->reg_basis;
                zustand.rahmen = rahmen;
                zustand.sp = *sp_zgr;
                if (faden != NULL && faden->ist_faser)
                {
                    zustand.reg_ende = reg_stapel + reg_kapazität < faden->reg_ende
                        ? reg_stapel + reg_kapazität : faden->reg_ende;
                    zustand.rahmen_ende = rahmen_stapel + rahmen_kapazität < faden->rahmen_ende - 1
                        ? rahmen_stapel + rahmen_kapazität : faden->rahmen_ende - 1;
                    zustand.sp_grenze = faden->sp_grenze;
                    zustand.faser_abstand = 0 - vm_adresse(mem, faden->faserblock->versatz);
                    zustand.faser_belegt = faden->faserblock->belegt;
                }
                zustand.min_adresse = bereiche != NULL && bereiche->hat_zerstörte ? UINT64_MAX : SPF_VM_NULLSEITE;
                SPF_vm_jit_grund_e grund = vm_jit_laufen(jit, &zustand, code);

                tiefe = (g32)(zustand.rahmen - rahmen_stapel);
                rahmen = zustand.rahmen;
                nächster_reg_platz = rahmen->reg_basis +
                    ((SPF_vm_routine_t*)bis_sf_element(&prog->routinen, (n64)rahmen->routine_id))->register_anzahl;
                *sp_zgr = zustand.sp;
                *schritte_zgr += vorher - zustand.rest;
                if (faden != NULL)
                {
                    faden->kontingent = zustand.rest;
                }
                g32 rückgabe_reg = rahmen[1].rückgabe_reg;
                if (grund == SPF_VM_JIT_RÜCKKEHR && rückgabe_reg != SPF_IR_WERT_UNGÜLTIG)
                {
                    reg_stapel[rahmen->reg_basis + rückgabe_reg] = zustand.rückgabe[0];
                }
                if (profil != NULL)
                {
                    letzte_tiefe = tiefe;
                    letzter_pc = vm_profil_stelle(prog, rahmen);
                }
                jit_auslassen = grund == SPF_VM_JIT_BEFEHL;
                jit_prüfen = !jit_auslassen;
                continue;
            }
        }
        jit_auslassen = false;
        jit_prüfen = false;

        if (inspektion != NULL)
        {
            ebene.tiefe = tiefe;
            if (!inspektion->VorBefehl(inspektion->kontext, &ebene))
            {
                erg.erfolgreich = false;
                erg.schritte_ausgeführt = *schritte_zgr;
                erg.fehler_text = bis_text("VM: Abgebrochen");
                goto ende;
            }
        }

        SPF_vm_befehl_t* bef = bis_sf_element(&prog->befehle, (n64)rahmen->pc);
        letzte_tiefe = tiefe;
        letzter_pc = rahmen->pc;
        rahmen->pc += 1;
        *schritte_zgr += 1;
        if (faden != NULL)
        {
            faden->kontingent -= 1;
        }

        SPF_vm_wert_t* regs = reg_stapel + rahmen->reg_basis;
        if (rennen_prüft(rennen))
        {
            vm_rennen_vor_befehl(
                rennen, vm_faden_renn_platz(faden), rahmen->pc - 1, mem, prüf_größe, bereiche, bef, regs, *sp_zgr);
        }

        // 128-Bit-Zahlen und Bündel (Vergleiche tragen den Operandentyp in imm_ganz)
        w32 ist_vergleich = bef->op >= SPF_IR_OP_GLEICH && bef->op <= SPF_IR_OP_GRÖSSER_GLEICH;
        SPF_ir_typ_e typ_128 = ist_vergleich ? (SPF_ir_typ_e)bef->imm_ganz : bef->typ;
        if (typ_128 >= SPF_IR_TYP_G128)
        {
            const char* fehler = NULL;
            w32 behandelt = spf_ir_typ_ist_bündel(typ_128)
                ? vm_bündel_ausführen(prog, bef, typ_128, regs, überlauf_prüfung, &fehler)
                : vm_128_ausführen(bef->op, typ_128, regs, bef->ziel, bef->a, bef->b, überlauf_prüfung, &fehler);
            if (fehler != NULL)
            {
                if (bef->panik_routine > 0)
                {
                    panik_grund = strstr(fehler, "Division") != NULL ? 2 : strstr(fehler, "Modulo") != NULL ? 3 : 1;
                    goto panik_ort;
                }
                erg.erfolgreich = false;
                erg.schritte_ausgeführt = *schritte_zgr;
                erg.fehler_text = bis_text((char*)fehler);
                goto ende;
            }
            if (behandelt)
            {
                continue;
            }
        }

        switch (bef->op)
        {
            case SPF_IR_OP_KONST_GANZ:
                regs[bef->ziel].q = sss_128_neu((n64)bef->imm_ganz, (n64)bef->imm_hoch);
                break;

            case SPF_IR_OP_KONST_DEZIMAL:
                regs[bef->ziel].d = bef->typ == SPF_IR_TYP_D32 ? (d64)(d32)bef->imm_dezimal : bef->imm_dezimal;
                break;

            case SPF_IR_OP_KONST_BOOL:
                regs[bef->ziel].g = bef->imm_ganz != 0 ? 1 : 0;
                break;

            case SPF_IR_OP_KONST_TEXT:
                regs[bef->ziel].n = vm_adresse(mem, prog->text_verbunde + (n64)bef->imm_ganz * 16);
                break;

            case SPF_IR_OP_KONST_NICHTS:
                regs[bef->ziel].n = 0;
                break;

            case SPF_IR_OP_KOPIE:
                regs[bef->ziel] = regs[bef->a];
                break;

            case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
            case SPF_IR_OP_BÜNDEL_BITS:
                vm_bündel_auslesen(bef, regs);
                break;

            case SPF_IR_OP_PARAMETER:
            {
                g32 p_idx = (g32)bef->imm_ganz;
                if (p_idx >= 0 && p_idx < rahmen->param_anzahl)
                {
                    regs[bef->ziel] = reg_stapel[rahmen->param_basis + p_idx];
                }
                else if (bef->typ == SPF_IR_TYP_ZEIGER)
                {
                    // Eintrittsroutine (z. B. Ausführen(parameter | []text)): gültigen null-initialisierten Speicher liefern
                    n64 adr = vm_ausrichten(*sp_zgr, 8);
                    if (adr + 64 <= sp_grenze)
                    {
                        memset(mem + adr, 0, 64);
                        *sp_zgr = adr + 64;
                        regs[bef->ziel].n = vm_adresse(mem, adr);
                    }
                    else
                    {
                        regs[bef->ziel].n = 0;
                    }
                }
                else
                {
                    regs[bef->ziel].n = 0;
                }
            } break;

            case SPF_IR_OP_ADD:
            case SPF_IR_OP_SUB:
            case SPF_IR_OP_MUL:
            {
                if (spf_ir_typ_ist_dezimal(bef->typ))
                {
                    if (bef->op == SPF_IR_OP_ADD)      regs[bef->ziel].d = regs[bef->a].d + regs[bef->b].d;
                    else if (bef->op == SPF_IR_OP_SUB) regs[bef->ziel].d = regs[bef->a].d - regs[bef->b].d;
                    else                               regs[bef->ziel].d = regs[bef->a].d * regs[bef->b].d;
                    if (bef->typ == SPF_IR_TYP_D32) regs[bef->ziel].d = (d64)(d32)regs[bef->ziel].d;
                }
                else
                {
                    if (!vm_ganzzahl_rechnen(bef->op, bef->typ, regs[bef->a], regs[bef->b], überlauf_prüfung, &regs[bef->ziel]))
                    {
                        if (bef->panik_routine > 0)
                        {
                            panik_grund = 1;
                            goto panik_ort;
                        }
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Ganzzahl-Überlauf");
                        goto ende;
                    }
                }
            } break;

            case SPF_IR_OP_ADD_UMBRUCH:
            case SPF_IR_OP_SUB_UMBRUCH:
            case SPF_IR_OP_MUL_UMBRUCH:
            {
                (void)vm_ganzzahl_rechnen(bef->op, bef->typ, regs[bef->a], regs[bef->b], false, &regs[bef->ziel]);
            } break;

            case SPF_IR_OP_DIV:
                if (spf_ir_typ_ist_dezimal(bef->typ))
                {
                    if (regs[bef->b].d == 0.0)
                    {
                        if (bef->panik_routine > 0)
                        {
                            panik_grund = 2;
                            goto panik_ort;
                        }
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Division durch Null");
                        goto ende;
                    }
                    regs[bef->ziel].d = regs[bef->a].d / regs[bef->b].d;
                    if (bef->typ == SPF_IR_TYP_D32) regs[bef->ziel].d = (d64)(d32)regs[bef->ziel].d;
                }
                else if (spf_ir_typ_ist_vorzeichenlos(bef->typ))
                {
                    if (regs[bef->b].n == 0)
                    {
                        if (bef->panik_routine > 0)
                        {
                            panik_grund = 2;
                            goto panik_ort;
                        }
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Division durch Null");
                        goto ende;
                    }
                    regs[bef->ziel].n = regs[bef->a].n / regs[bef->b].n;
                }
                else
                {
                    if (regs[bef->b].g == 0)
                    {
                        if (bef->panik_routine > 0)
                        {
                            panik_grund = 2;
                            goto panik_ort;
                        }
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Division durch Null");
                        goto ende;
                    }
                    regs[bef->ziel].g = spf_ir_ganz_teilen(regs[bef->a].g, regs[bef->b].g, false, bef->typ);
                }
                break;

            case SPF_IR_OP_MOD:
                if (spf_ir_typ_ist_vorzeichenlos(bef->typ))
                {
                    if (regs[bef->b].n == 0)
                    {
                        if (bef->panik_routine > 0)
                        {
                            panik_grund = 3;
                            goto panik_ort;
                        }
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Modulo durch Null");
                        goto ende;
                    }
                    regs[bef->ziel].n = regs[bef->a].n % regs[bef->b].n;
                }
                else
                {
                    if (regs[bef->b].g == 0)
                    {
                        if (bef->panik_routine > 0)
                        {
                            panik_grund = 3;
                            goto panik_ort;
                        }
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Modulo durch Null");
                        goto ende;
                    }
                    regs[bef->ziel].g = spf_ir_ganz_teilen(regs[bef->a].g, regs[bef->b].g, true, bef->typ);
                }
                break;

            case SPF_IR_OP_NEG:
                if (spf_ir_typ_ist_dezimal(bef->typ))
                    regs[bef->ziel].d = -regs[bef->a].d;
                else
                    regs[bef->ziel].g = spf_ir_ganz_kürzen((g64)(0 - regs[bef->a].n), bef->typ); // umbrechend, auch für die kleinste Zahl
                break;

            case SPF_IR_OP_GLEICH:
            case SPF_IR_OP_UNGLEICH:
            case SPF_IR_OP_KLEINER:
            case SPF_IR_OP_KLEINER_GLEICH:
            case SPF_IR_OP_GRÖSSER:
            case SPF_IR_OP_GRÖSSER_GLEICH:
            {
                // Typ des Operanden aus dem Vergleichskontext:
                // Wir pruefen ob Dezimal ueber die IR-Routine nicht noetig, wenn wir
                // fuer Dezimalvergleiche imm_ganz oder Wertvergleich nutzen ->
                // besser: ganz_wert im Senker nicht gesetzt, also pruefen wir sauber!
                // Hinweis: imm_ganz == 1 koennte fuer Dezimal markiert werden; einfacher:
                // wir lesen die Routine-Werttypen nicht zur Laufzeit -> wir tragen den Operandentyp
                // in imm_ganz ein! (Siehe vm_übersetzen!)
                SPF_ir_typ_e op_typ = (SPF_ir_typ_e)bef->imm_ganz;
                w32 r_bool = false;
                if (spf_ir_typ_ist_dezimal(op_typ))
                {
                    d64 la = regs[bef->a].d;
                    d64 rb = regs[bef->b].d;
                    switch (bef->op)
                    {
                        case SPF_IR_OP_GLEICH:         r_bool = (la == rb); break;
                        case SPF_IR_OP_UNGLEICH:       r_bool = (la != rb); break;
                        case SPF_IR_OP_KLEINER:        r_bool = (la < rb); break;
                        case SPF_IR_OP_KLEINER_GLEICH: r_bool = (la <= rb); break;
                        case SPF_IR_OP_GRÖSSER:        r_bool = (la > rb); break;
                        case SPF_IR_OP_GRÖSSER_GLEICH: r_bool = (la >= rb); break;
                        default: break;
                    }
                }
                else if (spf_ir_typ_ist_vorzeichenlos(op_typ) || op_typ == SPF_IR_TYP_ZEIGER)
                {
                    n64 la = regs[bef->a].n;
                    n64 rb = regs[bef->b].n;
                    switch (bef->op)
                    {
                        case SPF_IR_OP_GLEICH:         r_bool = (la == rb); break;
                        case SPF_IR_OP_UNGLEICH:       r_bool = (la != rb); break;
                        case SPF_IR_OP_KLEINER:        r_bool = (la < rb); break;
                        case SPF_IR_OP_KLEINER_GLEICH: r_bool = (la <= rb); break;
                        case SPF_IR_OP_GRÖSSER:        r_bool = (la > rb); break;
                        case SPF_IR_OP_GRÖSSER_GLEICH: r_bool = (la >= rb); break;
                        default: break;
                    }
                }
                else
                {
                    g64 la = regs[bef->a].g;
                    g64 rb = regs[bef->b].g;
                    switch (bef->op)
                    {
                        case SPF_IR_OP_GLEICH:         r_bool = (la == rb); break;
                        case SPF_IR_OP_UNGLEICH:       r_bool = (la != rb); break;
                        case SPF_IR_OP_KLEINER:        r_bool = (la < rb); break;
                        case SPF_IR_OP_KLEINER_GLEICH: r_bool = (la <= rb); break;
                        case SPF_IR_OP_GRÖSSER:        r_bool = (la > rb); break;
                        case SPF_IR_OP_GRÖSSER_GLEICH: r_bool = (la >= rb); break;
                        default: break;
                    }
                }
                regs[bef->ziel].g = r_bool ? 1 : 0;
            } break;

            case SPF_IR_OP_NICHT:
                regs[bef->ziel].g = (regs[bef->a].g == 0) ? 1 : 0;
                break;

            case SPF_IR_OP_BIT_NICHT:
                regs[bef->ziel].g = spf_ir_ganz_kürzen(~regs[bef->a].g, bef->typ);
                break;

            case SPF_IR_OP_BIT_UND:
                regs[bef->ziel].n = regs[bef->a].n & regs[bef->b].n;
                break;

            case SPF_IR_OP_BIT_ODER:
                regs[bef->ziel].n = regs[bef->a].n | regs[bef->b].n;
                break;

            case SPF_IR_OP_BIT_XOR:
                regs[bef->ziel].n = regs[bef->a].n ^ regs[bef->b].n;
                break;

            case SPF_IR_OP_SCHIEBEN_LINKS:
                regs[bef->ziel].g = spf_ir_ganz_kürzen((g64)(regs[bef->a].n << (regs[bef->b].n & 63ULL)), bef->typ);
                break;

            case SPF_IR_OP_SCHIEBEN_RECHTS:
                if (spf_ir_typ_ist_vorzeichenlos(bef->typ))
                    regs[bef->ziel].n = regs[bef->a].n >> (regs[bef->b].n & 63ULL);
                else
                    regs[bef->ziel].g = regs[bef->a].g >> (regs[bef->b].n & 63ULL);
                break;

            case SPF_IR_OP_WANDELN:
                regs[bef->ziel] = vm_wert_wandeln(regs[bef->a], (SPF_ir_typ_e)bef->imm_ganz, bef->typ);
                break;

            case SPF_IR_OP_ALLOKA:
            {
                n64 größe = bef->imm_ganz > 0 ? (n64)bef->imm_ganz : 8;
                n64 adr = vm_ausrichten(*sp_zgr, 8);
                if (adr + größe > sp_grenze && vm_faser_sp_reicht(faden, adr + größe))
                {
                    sp_grenze = faden->sp_grenze;
                }
                if (adr + größe > sp_grenze)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Speicherüberlauf bei Allokation");
                    goto ende;
                }
                memset(mem + adr, 0, (size_t)größe);
                *sp_zgr = adr + größe;
                regs[bef->ziel].n = vm_adresse(mem, adr);
            } break;

            case SPF_IR_OP_GLOBAL_ADRESSE:
            {
                if (bef->imm_ganz < 0 || (n64)bef->imm_ganz >= bis_sf_anzahl(&prog->global_versätze))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültige Global-ID");
                    goto ende;
                }
                regs[bef->ziel].n = vm_adresse(mem, bis_sf_wert(&prog->global_versätze, (n64)bef->imm_ganz));
            } break;

            case SPF_IR_OP_ROUTINE_ADRESSE:
                // Das Kennzeichen unterscheidet Routine 0 von einem genullten Wert
                regs[bef->ziel].n = (n64)bef->imm_ganz | SPF_VM_ROUTINENWERT;
                break;

            case SPF_IR_OP_VTABLE_ADRESSE:
            {
                if (bef->imm_ganz < 0 || (n64)bef->imm_ganz >= bis_sf_anzahl(&prog->vtable_versätze))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültige VTable-ID");
                    goto ende;
                }
                regs[bef->ziel].n = vm_adresse(mem, bis_sf_wert(&prog->vtable_versätze, (n64)bef->imm_ganz));
            } break;

            case SPF_IR_OP_ADRESSE_VERSATZ:
                regs[bef->ziel].n = regs[bef->a].n + (n64)bef->imm_ganz;
                break;

            case SPF_IR_OP_ADRESSE_INDEX:
                regs[bef->ziel].n = (n64)((g64)regs[bef->a].n + regs[bef->b].g * bef->imm_ganz);
                break;

            case SPF_IR_OP_LADEN:
            {
                if (!vm_speicher_lesen(mem, prüf_größe, bereiche, regs[bef->a].n, bef->typ, &regs[bef->ziel]))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff beim Lesen");
                    goto ende;
                }
            } break;

            case SPF_IR_OP_SPEICHERN:
            {
                if (!vm_speicher_schreiben(mem, prüf_größe, bereiche, regs[bef->a].n, bef->typ, regs[bef->b]))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff beim Schreiben");
                    goto ende;
                }
            } break;

            case SPF_IR_OP_PROTOKOLL_ZEILE:
            {
                FILE* ziel = opt->warnung_ausgabe != NULL ? opt->warnung_ausgabe : stderr;
                const char* stufe = NULL;
                const char* nachricht = NULL;
                n64 stufe_länge = 0;
                n64 nachricht_länge = 0;
                if (!vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->a].n, &stufe, &stufe_länge) ||
                    !vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->b].n, &nachricht, &nachricht_länge))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff beim Protokollieren");
                    goto ende;
                }
                fflush(opt->ausgabe != NULL ? opt->ausgabe : stdout);
                fprintf(ziel, "%.*s: %.*s\n", (int)stufe_länge, stufe_länge > 0 ? stufe : "",
                    (int)nachricht_länge, nachricht_länge > 0 ? nachricht : "");
                fflush(ziel);
            } break;

            case SPF_IR_OP_LECK_MELDEN:
            {
                FILE* ziel = opt->warnung_ausgabe != NULL ? opt->warnung_ausgabe : stderr;
                if (regs[bef->a].n != 0 || regs[bef->b].n != 0)
                {
                    fflush(stdout);
                }
                if (regs[bef->a].n != 0)
                {
                    fprintf(ziel, "Warnung: Speicherleck, nicht freigegebene Blöcke aus umgebung/speicherwirt: %lld\n",
                        (long long)regs[bef->a].n);
                }
                if (regs[bef->b].n != 0)
                {
                    fprintf(ziel, "Warnung: Doppelte Freigaben über umgebung/speicherwirt: %lld\n",
                        (long long)regs[bef->b].n);
                }
                fflush(ziel);
            } break;

            case SPF_IR_OP_WERKBANK:
            {
                BIS_text_t meldung = bis_text("VM: Die Werkbank steht hier nicht zur Verfügung");
                if (bef->imm_ganz == SPF_WERKBANK_CODE_BAUEN)
                {
                    BIS_text_t* werte = speicher->Anfordern(speicher, bef->arg_anzahl * (g64)sizeof(BIS_text_t));
                    w32 lesbar = faden == NULL;
                    for (g32 k = 0; k < bef->arg_anzahl && lesbar; ++k)
                    {
                        const char* daten = NULL;
                        n64 länge = 0;
                        n64 adresse = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)(bef->arg_start + k))].n;
                        lesbar = vm_text_lesen(mem, prüf_größe, bereiche, adresse, &daten, &länge) && länge <= INT32_MAX;
                        werte[k] = (BIS_text_t){ .daten = (char*)daten, .größe = (g64)länge };
                    }
                    n64 code = 0;
                    meldung = bis_text("VM: Der Wert einer Lücke in #code ist nicht lesbar");
                    if (!lesbar || !vm_code_bauen(speicher, mem, prog->globale_bytes, prog->text_bereich, werte,
                            bef->arg_anzahl, &code, &meldung))
                    {
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = meldung;
                        goto ende;
                    }
                    regs[bef->ziel] = (SPF_vm_wert_t){ .q = { 0, 0 } };
                    regs[bef->ziel].n = code;
                    break;
                }
                w32 ist_knotenruf = spf_werkbank_ruf_ist_knoten(bef->imm_ganz);
                n64 erstes = bef->arg_anzahl > 0
                    ? regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start)].n : 0;
                const SYN_knoten_t* dekl = NULL;
                w32 ist_rumpfruf = bef->imm_ganz == SPF_WERKBANK_SYMBOL_RUMPF;
                if (bef->imm_ganz == SPF_WERKBANK_CODE_KNOTEN || (ist_knotenruf && (erstes & VM_CODEKNOTEN) != 0) ||
                    (ist_rumpfruf && vm_symbol_deklaration(prog, mem, erstes, &dekl)))
                {
                    BIS_text_t code = bis_text("");
                    const char* daten = NULL;
                    n64 länge = 0;
                    w32 gelungen = faden == NULL;
                    meldung = bis_text("VM: Syntaxknoten von Code gehen nicht in einem Programm, das Fäden startet");
                    if (gelungen && bef->imm_ganz == SPF_WERKBANK_CODE_KNOTEN)
                    {
                        gelungen = vm_text_lesen(mem, prüf_größe, bereiche, erstes, &daten, &länge) && länge <= INT32_MAX;
                        code = (BIS_text_t){ .daten = (char*)daten, .größe = (g64)länge };
                        meldung = bis_text("VM: Der Code ist nicht lesbar");
                    }
                    g64 feld = bef->arg_anzahl > 1
                        ? regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start + 1)].g : 0;
                    n64 wert = 0;
                    if (!gelungen || !vm_code_knoten_ruf(speicher, prog, opt, mem, (g32)bef->imm_ganz, code, dekl, erstes, feld, &wert,
                            &meldung))
                    {
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = meldung;
                        goto ende;
                    }
                    if (bef->typ != SPF_IR_TYP_EINHEIT)
                    {
                        regs[bef->ziel] = (SPF_vm_wert_t){ .q = { 0, 0 } };
                        regs[bef->ziel].n = wert;
                    }
                    break;
                }
                if (ist_knotenruf && erstes >> 32 == 0)
                {
                    meldung = bis_text("VM: Diese Knotenkennung verweist auf keinen Knoten");
                }
                if (ist_rumpfruf)
                {
                    meldung = bis_text(SPF_MELDUNG_SYMBOL_UNBEKANNT);
                }
                if (faden != NULL)
                {
                    meldung = bis_text("VM: Die Werkbank geht noch nicht in einem Programm, das Fäden startet");
                }
                if (opt->werkbank == NULL || faden != NULL || (ist_knotenruf && erstes >> 32 == 0))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = meldung;
                    goto ende;
                }
                n64 argumente[SPF_WERKBANK_MAX_ARGUMENTE] = {0};
                for (g32 k = 0; k < bef->arg_anzahl && k < SPF_WERKBANK_MAX_ARGUMENTE; ++k)
                {
                    argumente[k] = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)(bef->arg_start + k))].n;
                }
                // Das Ende des Textbereichs steht in seinen ersten 8 Byte
                n64* text_ende = (n64*)(mem + prog->globale_bytes);
                if (*text_ende == 0)
                {
                    *text_ende = prog->globale_bytes + 8;
                }
                vm_sicht_t v = {
                    .kontext = {
                        .speicher = speicher, .prog = prog, .mem = mem, .mem_größe = mem_größe, .sp_zgr = sp_zgr,
                        .reg_stapel = reg_stapel + nächster_reg_platz,
                        .rahmen_stapel = rahmen_stapel + tiefe + 1,
                        .reg_kapazität = reg_kapazität - nächster_reg_platz,
                        .rahmen_kapazität = rahmen_kapazität - (tiefe + 1),
                        .max_schritte = max_schritte, .schritte_zgr = schritte_zgr, .opt = opt, .faden = faden,
                        .bereiche = bereiche, .umgebung_adr = rahmen->umgebung_adr,
                    },
                    .text_ende = text_ende,
                };
                SPF_vm_sicht_t sicht = {
                    .vm = &v,
                    .selbst_schema = prog->modul != NULL ? prog->modul->selbst_schema : NULL,
                    .TextLesen = vm_sicht_text_lesen,
                    .TextAnlegen = vm_sicht_text_anlegen,
                    .BereichAnfordern = vm_sicht_bereich_anfordern,
                    .BereichFreigeben = vm_sicht_bereich_freigeben,
                    .Rufen = vm_sicht_rufen,
                };
                n64 ergebnis = 0;
                w32 ausgeführt = opt->werkbank->Ausführen(opt->werkbank->kontext, &sicht, (g32)bef->imm_ganz,
                    argumente, bef->arg_anzahl, &ergebnis, &meldung);
                if (!ausgeführt)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = meldung;
                    goto ende;
                }
                if (bef->ziel != SPF_IR_WERT_UNGÜLTIG)
                {
                    regs[bef->ziel] = (SPF_vm_wert_t){ .q = { 0, 0 } };
                    regs[bef->ziel].n = ergebnis;
                }
            } break;

            case SPF_IR_OP_FADEN_STARTEN:
            case SPF_IR_OP_FADEN_WARTEN:
            case SPF_IR_OP_FADEN_LOSLÖSEN:
            {
                const char* fehler = NULL;
                if (faden == NULL)
                {
                    fehler = bef->op == SPF_IR_OP_FADEN_WARTEN
                        ? SPF_VM_MELDUNG_WARTEN_UNGESTARTET
                        : bef->op == SPF_IR_OP_FADEN_LOSLÖSEN
                        ? SPF_VM_MELDUNG_LOSLÖSEN_UNGESTARTET
                        : opt->fäden_verboten
                        ? "VM: Fäden sind in der Erstellungszeit-Ausführung (#!) nicht erlaubt"
                        : !bis_bs_hat_fäden()
                        ? "VM: Fäden gibt es auf dieser Plattform (WebAssembly) nicht"
                        : "VM: Fäden brauchen dieselbe Erlaubnis wie fremder Code (»--ohne-fremd« verbietet sie)";
                }
                else if (bef->op == SPF_IR_OP_FADEN_STARTEN)
                {
                    n64 stapel = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start)].n;
                    n64 kennung = 0;
                    fehler = vm_faden_starten(
                        faden, regs[bef->a].n, regs[bef->b].n, stapel, rahmen->umgebung_adr, &kennung);
                    regs[bef->ziel].n = kennung;
                }
                else if (bef->op == SPF_IR_OP_FADEN_WARTEN)
                {
                    vm_faser_in_c(faden, true);
                    fehler = vm_faden_warten(faden, regs[bef->a].n);
                    vm_faser_in_c(faden, false);
                }
                else
                {
                    fehler = vm_faden_loslösen(faden->lauf, regs[bef->a].n);
                }
                if (fehler != NULL)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text((char*)fehler);
                    goto ende;
                }
            } break;

            case SPF_IR_OP_FASER_STARTEN:
            {
                const char* fehler = NULL;
                n64 gestartet = 0;
                if (faden != NULL)
                {
                    n64 stapel = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start)].n;
                    fehler = vm_faser_starten(
                        faden, regs[bef->a].n, regs[bef->b].n, stapel, rahmen->umgebung_adr, &gestartet);
                }
                else if (opt->fäden_verboten)
                {
                    fehler = "VM: Fasern sind in der Erstellungszeit-Ausführung (#!) nicht erlaubt";
                }
                else if (bis_bs_hat_fäden())
                {
                    fehler = "VM: Fasern brauchen dieselbe Erlaubnis wie fremder Code (»--ohne-fremd« verbietet sie)";
                }
                if (fehler != NULL)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text((char*)fehler);
                    goto ende;
                }
                regs[bef->ziel].n = gestartet; // in WebAssembly immer 0: Dort meldet `Starten` einen Fehler
            } break;

            case SPF_IR_OP_FASER_NACHGEBEN: vm_faser_nachgeben(faden); break;

            case SPF_IR_OP_ADRESSE_WARTEN:
            {
                n64 erwartet = regs[bef->b].n;
                g64 nanos = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start)].g;
                SPF_vm_wert_t leer = {0};
                SPF_vm_wert_t steht = {0};
                w32 gut = vm_atomar(mem, prüf_größe, bereiche, SPF_IR_OP_ATOMAR_LADEN, SPF_IR_TYP_N64, regs[bef->a].n,
                    leer, leer, &steht);
                w32 wartet = gut && steht.n == erwartet && nanos != 0;
                w32 allein = faden == NULL || faden->ausgabe_geliehen; // spf_vm_ebene_rufen: Alle anderen stehen
                const char* verboten = wartet && !allein ? vm_faser_darf_warten(faden, nanos) : NULL;
                if (!gut || verboten != NULL || (wartet && allein && nanos < 0))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = verboten != NULL ? bis_text((char*)verboten) : bis_text(gut
                        ? "VM: Warten ohne einen anderen Faden, der wecken könnte"
                        : "VM: Ungültiger Speicherzugriff beim Warten an einer Adresse");
                    goto ende;
                }
                n64 wert = steht.n != erwartet;
                if (wartet && !allein)
                {
                    wert = vm_adresse_warten(faden, regs[bef->a].n, erwartet, nanos);
                }
                else if (wartet)
                {
                    bis_bs_schlafen_ms(vm_nanos_in_ms(nanos)); // allein ändert niemand den Wert
                }
                regs[bef->ziel].n = wert;
            } break;

            case SPF_IR_OP_ADRESSE_WECKEN:
                if (faden != NULL)
                {
                    vm_adresse_wecken(regs[bef->a].n, regs[bef->b].n);
                }
                break;

            // Ohne Fäden, etwa in »#!«, gibt es keine Netzabfrage; std/netz meldet dann FadenFehler
            case SPF_IR_OP_FASER_DIENST:
            {
                n64 ergebnis = 0;
                const char* fehler = faden != NULL
                    ? vm_faser_dienst(faden, regs[bef->a].n, regs[bef->b].n, &ergebnis) : NULL;
                if (fehler != NULL)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text((char*)fehler);
                    goto ende;
                }
                regs[bef->ziel].n = ergebnis;
            } break;

            case SPF_IR_OP_ATOMAR_LADEN:
            case SPF_IR_OP_ATOMAR_SPEICHERN:
            case SPF_IR_OP_ATOMAR_ADDIEREN:
            case SPF_IR_OP_ATOMAR_TAUSCHEN:
            case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN:
            {
                SPF_vm_wert_t neu = {0};
                if (bef->op == SPF_IR_OP_ATOMAR_TAUSCHEN_WENN)
                {
                    neu = regs[bis_sf_wert(&prog->aufruf_argumente, (n64)bef->arg_start)];
                }
                SPF_vm_wert_t alt = {0};
                SPF_vm_wert_t wert = bef->op == SPF_IR_OP_ATOMAR_LADEN ? alt : regs[bef->b];
                w32 gut = rennen_prüft(rennen)
                    ? vm_rennen_atomar(rennen, vm_faden_renn_platz(faden), vm_rennen_atomar_pc(rennen, rahmen, tiefe), mem, prüf_größe, bereiche,
                          bef->op, bef->typ, regs[bef->a].n, wert, neu, &alt)
                    : vm_atomar(mem, prüf_größe, bereiche, bef->op, bef->typ, regs[bef->a].n, wert, neu, &alt);
                if (!gut)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff bei atomarer Operation");
                    goto ende;
                }
                if (bef->op != SPF_IR_OP_ATOMAR_SPEICHERN)
                {
                    regs[bef->ziel] = alt;
                }
            } break;

            case SPF_IR_OP_NULLEN:
            case SPF_IR_OP_KOPIEREN:
            case SPF_IR_OP_SPEICHER_KOPIEREN:
            case SPF_IR_OP_SPEICHER_SETZEN:
            case SPF_IR_OP_SPEICHER_VERGLEICHEN:
            case SPF_IR_OP_TEXT_VERGLEICHEN:
            case SPF_IR_OP_MATHE:
            {
                const char* fehler = vm_block_befehl(prog, mem, prüf_größe, bereiche, bef, regs);
                if (fehler != NULL)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text((char*)fehler);
                    goto ende;
                }
            } break;

            case SPF_IR_OP_STAPELVERLAUF:
            {
                // Wie sss_rt_stapelverlauf. Rückrufe aus C und neue Fäden fangen einen eigenen Rahmenstapel an
                n64 anzahl = 0;
                n64 platz = regs[bef->b].n;
                w32 passt = true;
                for (g32 t = tiefe; t >= 0 && passt && prog->modul != NULL; --t)
                {
                    g32 nummer = vm_rufstelle(prog, &rahmen_stapel[t]);
                    while (nummer > 0 && passt)
                    {
                        const SPF_ir_rufstelle_t* stelle = bis_sf_element(&prog->modul->rufstellen, (n64)nummer - 1);
                        nummer = stelle->außen;
                        if (stelle->routine == SPF_IR_RUFSTELLE_NUR_PROFIL)
                        {
                            continue;
                        }
                        if (stelle->routine < 0)
                        {
                            anzahl = 0;
                            continue;
                        }
                        if (anzahl < platz)
                        {
                            n8* ziel_p = vm_bereich(mem, prüf_größe, bereiche, regs[bef->a].n + anzahl * 48, 48);
                            passt = ziel_p != NULL;
                            if (passt)
                            {
                                n64 routine = (n64)bis_sf_wert(&prog->text_plätze, (n64)stelle->routine);
                                n64 datei = (n64)bis_sf_wert(&prog->text_plätze, (n64)stelle->datei);
                                memcpy(ziel_p, mem + prog->text_verbunde + routine * 16, 16);
                                memcpy(ziel_p + 16, mem + prog->text_verbunde + datei * 16, 16);
                                memcpy(ziel_p + 32, &stelle->zeile, 4);
                                memcpy(ziel_p + 36, &stelle->spalte, 4);
                            }
                        }
                        anzahl += 1;
                    }
                }
                if (!passt)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff beim Stapelverlauf");
                    goto ende;
                }
                regs[bef->ziel].n = anzahl;
            } break;

            case SPF_IR_OP_PROGRAMM_ARGUMENTE:
            {
                n64 länge = (n64)opt->argumente.größe;
                n64 platz = regs[bef->b].n;
                n64 anzahl = länge < platz ? länge : platz;
                if (anzahl > 0)
                {
                    n8* ziel_p = vm_bereich(mem, prüf_größe, bereiche, regs[bef->a].n, anzahl);
                    if (ziel_p == NULL)
                    {
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff bei ProgrammArgumente");
                        goto ende;
                    }
                    memcpy(ziel_p, opt->argumente.daten, (size_t)anzahl);
                }
                regs[bef->ziel].n = länge;
            } break;

            case SPF_IR_OP_AUSGABE:
            {
                if (bef->imm_ganz == SYN_AUSGABE_ANFANG)
                {
                    vm_lauf_ausgabe_sperren(faden);
                    break;
                }
                if (bef->imm_ganz == SYN_AUSGABE_ENDE)
                {
                    vm_ausgabe_schreiben_faden(speicher, opt, faden, "\n", 1);
                    vm_lauf_ausgabe_freigeben(faden);
                    break;
                }
                if (bef->imm_ganz == SYN_AUSGABE_ROH_TEXT)
                {
                    const char* daten = NULL;
                    n64 länge = 0;
                    if (vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->a].n, &daten, &länge) && länge > 0)
                    {
                        vm_ausgabe_schreiben_faden(speicher, opt, faden, daten, (size_t)länge);
                    }
                    break;
                }
                if (bef->imm_ganz == SYN_AUSGABE_DEZIMAL_BYTES)
                {
                    n64 adr = regs[bef->a].n;
                    n8* zahl_p = vm_bereich(mem, prüf_größe, bereiche, adr, 32 + 512);
                    if (zahl_p == NULL)
                    {
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff bei der Zahlenwandlung");
                        goto ende;
                    }
                    vm_dezimal_bytes(zahl_p);
                    break;
                }
                if (bef->imm_ganz == SYN_AUSGABE_ROH)
                {
                    vm_lauf_ausgabe_sperren(faden);
                    n64 sicht = regs[bef->a].n;
                    n64 daten = 0, länge = 0;
                    const n8* sicht_p = vm_bereich(mem, prüf_größe, bereiche, sicht, 16);
                    if (sicht_p != NULL)
                    {
                        memcpy(&daten, sicht_p, 8);
                        memcpy(&länge, sicht_p + 8, 8);
                    }
                    const n8* daten_p = länge > 0 ? vm_bereich(mem, prüf_größe, bereiche, daten, länge) : NULL;
                    if (länge > 0 && daten_p == NULL)
                    {
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff bei der Ausgabe");
                        vm_lauf_ausgabe_freigeben(faden);
                        goto ende;
                    }
                    if (länge > 0)
                    {
                        vm_ausgabe_schreiben_faden(speicher, opt, faden, (const char*)daten_p, (size_t)länge);
                    }
                    vm_lauf_ausgabe_freigeben(faden);
                    break;
                }

                w32 komplett = (bef->imm_ganz == SYN_AUSGABE_WERT);
                const char* text_daten = NULL;
                n64 text_länge = 0;
                if (bef->typ == SPF_IR_TYP_TEXT &&
                    !vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->a].n, &text_daten, &text_länge))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültiger Speicherzugriff bei der Ausgabe eines Textes");
                    goto ende;
                }
                if (komplett)
                {
                    vm_lauf_ausgabe_sperren(faden);
                }
                char puffer[128];
                if (bef->typ == SPF_IR_TYP_TEXT)
                {
                    vm_ausgabe_text_debug(speicher, opt, faden, text_daten, (size_t)text_länge);
                }
                else if (bef->typ == SPF_IR_TYP_BOOL)
                {
                    const char* s = regs[bef->a].g != 0 ? "wahr" : "unwahr";
                    vm_ausgabe_schreiben_faden(speicher, opt, faden, s, strlen(s));
                }
                else if (spf_ir_typ_ist_dezimal(bef->typ))
                {
                    spf_vm_dezimal_text(puffer, regs[bef->a].d, bef->typ == SPF_IR_TYP_D32);
                    vm_ausgabe_schreiben_faden(speicher, opt, faden, puffer, strlen(puffer));
                }
                else if (spf_ir_typ_ist_128(bef->typ))
                {
                    sss_128_text(puffer, regs[bef->a].q, bef->typ == SPF_IR_TYP_G128);
                    vm_ausgabe_schreiben_faden(speicher, opt, faden, puffer, strlen(puffer));
                }
                else if (spf_ir_typ_ist_vorzeichenlos(bef->typ))
                {
                    int n = snprintf(puffer, sizeof(puffer), "%llu", (unsigned long long)regs[bef->a].n);
                    if (n > 0) vm_ausgabe_schreiben_faden(speicher, opt, faden, puffer, (size_t)n);
                }
                else
                {
                    int n = snprintf(puffer, sizeof(puffer), "%lld", (long long)regs[bef->a].g);
                    if (n > 0) vm_ausgabe_schreiben_faden(speicher, opt, faden, puffer, (size_t)n);
                }
                if (komplett)
                {
                    vm_ausgabe_schreiben_faden(speicher, opt, faden, "\n", 1);
                    vm_lauf_ausgabe_freigeben(faden);
                }
            } break;

            case SPF_IR_OP_AUFRUF:
            case SPF_IR_OP_AUFRUF_INDIREKT:
            {
                // imm 1: Aufruf über einen Routinenwert; sonst VTable-Eintrag (reine Routine-ID)
                if (bef->op == SPF_IR_OP_AUFRUF_INDIREKT && bef->imm_ganz == 1 &&
                    (regs[bef->a].n & SPF_VM_ROUTINENWERT) == 0)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Aufruf eines leeren Routinenwerts");
                    goto ende;
                }
                g32 ziel_id = (bef->op == SPF_IR_OP_AUFRUF_INDIREKT)
                    ? (g32)(regs[bef->a].n & ~SPF_VM_ROUTINENWERT)
                    : (g32)bef->imm_ganz;
                if (ziel_id < 0 || (n64)ziel_id >= bis_sf_anzahl(&prog->routinen))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Ungültige Routine-ID bei Aufruf");
                    goto ende;
                }
                if (tiefe + 1 >= rahmen_kapazität)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Maximale Aufruftiefe (Stack-Overflow) überschritten");
                    goto ende;
                }

                SPF_vm_routine_t* ziel_r = bis_sf_element(&prog->routinen, (n64)ziel_id);
                if (ziel_r->ist_fremd)
                {
                    BIS_text_t meldung = bis_text("");
                    SPF_vm_wert_t ergebnis = { .q = { 0, 0 } };
                    // Ein Callback betritt den Interpreter hinter diesem Stand, mit der umgebung dieses Rahmens
                    vm_rückruf_kontext_t kontext = {
                        .speicher = speicher, .prog = prog, .mem = mem, .mem_größe = mem_größe, .sp_zgr = sp_zgr,
                        .reg_stapel = reg_stapel + nächster_reg_platz,
                        .rahmen_stapel = rahmen_stapel + tiefe + 1,
                        .reg_kapazität = reg_kapazität - nächster_reg_platz,
                        .rahmen_kapazität = rahmen_kapazität - (tiefe + 1),
                        .max_schritte = max_schritte, .schritte_zgr = schritte_zgr, .opt = opt, .faden = faden,
                        .bereiche = bereiche, .umgebung_adr = rahmen->umgebung_adr,
                        .vorheriger = vm_rückruf_kontext_lesen(),
                    };
                    vm_rückruf_kontext_setzen(&kontext);
                    w32 anhalten = false;
                    w32 gelungen = vm_fremd_ausführen(prog, ziel_r, bef, regs, opt, &ergebnis, &meldung, faden, &anhalten);
                    vm_rückruf_kontext_setzen(kontext.vorheriger);
                    if (faden != NULL && vm_lauf_abgebrochen(faden->lauf))
                    {
                        // Nichts mehr anfassen: der Aufrufer ist vielleicht schon fort
                        erg.erfolgreich = false;
                        erg.fehler_text = bis_text("VM: Abgebrochen");
                        goto ende;
                    }
                    if (faden != NULL && ziel_r->liefert_fehlerstelle)
                    {
                        faden->sprünge_ohne_wechsel = SPF_VM_FEHLERSTELLE_SPRÜNGE;
                    }
                    if (gelungen && anhalten)
                    {
                        if (halt != NULL)
                        {
                            halt->wartet = true;
                            halt->rückgabe_typ = ziel_r->rückgabe_typ;
                            halt->erster_rahmen = rahmen_stapel[0];
                            halt->tiefe = tiefe;
                            halt->nächster_reg_platz = nächster_reg_platz;
                            erg.halt = halt;
                            goto ende;
                        }
                        gelungen = false;
                        meldung = bis_text("VM: Warten geht nur im Programmlauf, nicht in »#!«, einem globalen "
                            "Anfangswert oder einer Werkbank");
                    }
                    if (!gelungen)
                    {
                        erg.erfolgreich = false;
                        erg.schritte_ausgeführt = *schritte_zgr;
                        erg.fehler_text = meldung;
                        goto ende;
                    }
                    rückgabe_register[0] = ergebnis;
                    if (bef->ziel != SPF_IR_WERT_UNGÜLTIG)
                    {
                        regs[bef->ziel] = ergebnis;
                    }
                    break;
                }
                g32 param_basis = nächster_reg_platz;
                g32 neu_reg_basis = param_basis + bef->arg_anzahl;
                if (neu_reg_basis + ziel_r->register_anzahl >= reg_kapazität)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text("VM: Register-Stapelüberlauf bei Aufruf");
                    goto ende;
                }
                if (!vm_faser_reicht(faden, reg_stapel + neu_reg_basis + ziel_r->register_anzahl + 1, rahmen_stapel + tiefe + 3))
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = bis_text(SPF_VM_MELDUNG_FASER_STAPEL);
                    goto ende;
                }

                for (g32 k = 0; k < bef->arg_anzahl; ++k)
                {
                    g32 arg_reg = bis_sf_wert(&prog->aufruf_argumente, (n64)(bef->arg_start + k));
                    reg_stapel[param_basis + k] = regs[arg_reg];
                }

                n64 ererbte_umg = rahmen->umgebung_adr;
                rahmen->jit_fortsetzung = 0;
                jit_prüfen = true;
                tiefe += 1;
                rahmen_stapel[tiefe] = (SPF_vm_rahmen_t){
                    .routine_id = ziel_id,
                    .pc = ziel_r->code_start,
                    .rückgabe_reg = bef->ziel,
                    .reg_basis = neu_reg_basis,
                    .param_basis = param_basis,
                    .param_anzahl = bef->arg_anzahl,
                    .sp_vorher = *sp_zgr,
                    .umgebung_adr = ererbte_umg,
                };
                nächster_reg_platz = neu_reg_basis + ziel_r->register_anzahl;
            } break;

            case SPF_IR_OP_UMGEBUNG_LADEN:
                regs[bef->ziel].n = rahmen->umgebung_adr;
                break;

            case SPF_IR_OP_UMGEBUNG_SETZEN:
                rahmen->umgebung_adr = regs[bef->a].n;
                break;

            case SPF_IR_OP_UMGEBUNG_MERKEN:
                break; // nur native Einstiege brauchen die gemerkte umgebung

            case SPF_IR_OP_RÜCKRUF_ADRESSE:
            {
                BIS_text_t meldung = bis_text("VM: Fremder Code ist hier nicht erlaubt (nativ bauen mit --backend x64)");
                void* einstieg = NULL;
                if (opt->fremd != NULL)
                {
                    if (faden != NULL)
                    {
                        bis_bs_sperre_sperren(&faden->lauf->sperre); // legt ausführbaren Speicher an
                    }
                    einstieg = spf_fremd_rückruf_einstieg(opt->fremd, vm_rückruf_innen, prog, (g32)bef->imm_ganz, &meldung);
                    if (faden != NULL)
                    {
                        bis_bs_sperre_entsperren(&faden->lauf->sperre);
                    }
                }
                if (einstieg == NULL)
                {
                    erg.erfolgreich = false;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.fehler_text = meldung;
                    goto ende;
                }
                regs[bef->ziel].n = (n64)(uintptr_t)einstieg;
            } break;

            case SPF_IR_OP_PANIK:
            {
                erg.erfolgreich = false;
                erg.schritte_ausgeführt = *schritte_zgr;
                erg.panik_gesteuert = bef->imm_hoch != 0;
                const char* meldung = NULL;
                n64 meldung_länge = 0;
                if (bef->a != SPF_IR_WERT_UNGÜLTIG &&
                    vm_text_lesen(mem, prüf_größe, bereiche, regs[bef->a].n, &meldung, &meldung_länge) &&
                    meldung_länge < 0x10000)
                {
                    // Eigene Kopie: die Bytes leben nur so lange wie der Lauf
                    char* kopie = (char*)speicher->Anfordern(speicher, (g64)meldung_länge + 1);
                    memcpy(kopie, meldung, (size_t)meldung_länge);
                    kopie[meldung_länge] = '\0';
                    erg.fehler_text = (BIS_text_t){
                        .daten = kopie, .größe = (g32)meldung_länge, .länge = (g32)meldung_länge };
                }
                else if (bef->a == SPF_IR_WERT_UNGÜLTIG &&
                         bef->imm_ganz >= 0 && (n64)bef->imm_ganz < bis_sf_anzahl(&prog->texte))
                {
                    erg.fehler_text = bis_sf_wert(&prog->texte, (n64)bef->imm_ganz);
                }
                else
                {
                    erg.fehler_text = bis_text("VM: Panik ausgelöst");
                }
                goto ende;
            } break;

            case SPF_IR_OP_ERGEBNIS:
            {
                g32 idx = (g32)bef->imm_ganz;
                if (idx >= 0 && idx < 16)
                {
                    regs[bef->ziel] = rückgabe_register[idx];
                }
                else
                {
                    regs[bef->ziel].n = 0;
                }
            } break;

            case SPF_IR_OP_SPRUNG:
                rahmen->pc = bef->a;
                jit_prüfen = true;
                break;

            case SPF_IR_OP_VERZWEIGUNG:
                rahmen->pc = (regs[bef->a].g != 0) ? bef->b : (g32)bef->imm_ganz;
                jit_prüfen = true;
                break;

            case SPF_IR_OP_RÜCKGABE:
            {
                SPF_vm_wert_t ret_wert = { .n = 0 };
                if (bef->arg_anzahl > 0)
                {
                    for (g32 k = 0; k < bef->arg_anzahl && k < 16; ++k)
                    {
                        g32 arg_reg = bis_sf_wert(&prog->aufruf_argumente, (n64)(bef->arg_start + k));
                        rückgabe_register[k] = regs[arg_reg];
                    }
                    ret_wert = rückgabe_register[0];
                }
                else if (bef->a != SPF_IR_WERT_UNGÜLTIG)
                {
                    ret_wert = regs[bef->a];
                    rückgabe_register[0] = ret_wert;
                }

                g32 rückgabe_reg = rahmen->rückgabe_reg;
                *sp_zgr = rahmen->sp_vorher;
                nächster_reg_platz = rahmen->param_basis;
                tiefe -= 1;
                jit_prüfen = true;

                if (tiefe < 0)
                {
                    erg.erfolgreich = true;
                    erg.schritte_ausgeführt = *schritte_zgr;
                    erg.rückgabe_ganz = ret_wert.g;
                    erg.rückgabe_hoch = (g64)ret_wert.q.hi;
                    erg.rückgabe_dezimal = ret_wert.d;
                    if (opt->ergebnis_bytes > 0 && start_routine_id != prog->init_routine_id)
                    {
                        const n8* ergebnis_p = vm_bereich(mem, mem_größe, bereiche, ret_wert.n, opt->ergebnis_bytes);
                        if (ergebnis_p == NULL)
                        {
                            erg.erfolgreich = false;
                            erg.fehler_text = bis_text("VM: Ergebnis liegt außerhalb des Speichers");
                            goto ende;
                        }
                        erg.ergebnis_speicher = (n8*)speicher->Anfordern(speicher, (g64)opt->ergebnis_bytes);
                        memcpy(erg.ergebnis_speicher, ergebnis_p, (size_t)opt->ergebnis_bytes);
                        erg.vm_speicher = mem;
                        erg.vm_speicher_größe = prüf_größe;
                    }
                    goto ende;
                }

                if (rückgabe_reg != SPF_IR_WERT_UNGÜLTIG)
                {
                    SPF_vm_rahmen_t* aufrufer = &rahmen_stapel[tiefe];
                    reg_stapel[aufrufer->reg_basis + rückgabe_reg] = ret_wert;
                }
            } break;

            default:
                erg.erfolgreich = false;
                erg.schritte_ausgeführt = *schritte_zgr;
                erg.fehler_text = bis_text("VM: Unbekannter Bytecode-Befehl");
                goto ende;
        }
        continue;

    panik_ort:
    {
        // Rechenfalle mit Quellstelle: die Ortsroutine meldet selbst und kehrt nie zurück
        SPF_vm_routine_t* ziel_r = bis_sf_element(&prog->routinen, (n64)bef->panik_routine - 1);
        g32 param_basis = nächster_reg_platz;
        g32 neu_reg_basis = param_basis + 1;
        if (tiefe + 1 >= rahmen_kapazität || neu_reg_basis + ziel_r->register_anzahl >= reg_kapazität ||
            !vm_faser_reicht(faden, reg_stapel + neu_reg_basis + ziel_r->register_anzahl + 1, rahmen_stapel + tiefe + 3))
        {
            erg.erfolgreich = false;
            erg.schritte_ausgeführt = *schritte_zgr;
            erg.fehler_text = bis_text("VM: Maximale Aufruftiefe (Stack-Overflow) überschritten");
            goto ende;
        }
        reg_stapel[param_basis].q.lo = 0;
        reg_stapel[param_basis].q.hi = 0;
        reg_stapel[param_basis].n = (n64)panik_grund;
        n64 ererbte_umg = rahmen->umgebung_adr;
        rahmen->jit_fortsetzung = 0;
        jit_prüfen = true;
        tiefe += 1;
        rahmen_stapel[tiefe] = (SPF_vm_rahmen_t){
            .routine_id = bef->panik_routine - 1,
            .pc = ziel_r->code_start,
            .rückgabe_reg = SPF_IR_WERT_UNGÜLTIG,
            .reg_basis = neu_reg_basis,
            .param_basis = param_basis,
            .param_anzahl = 1,
            .sp_vorher = *sp_zgr,
            .umgebung_adr = ererbte_umg,
        };
        nächster_reg_platz = neu_reg_basis + ziel_r->register_anzahl;
    }
    }

    erg.erfolgreich = true;
    erg.schritte_ausgeführt = *schritte_zgr;
ende:
    if (profil != NULL && !vm_faden_abgebrochen(faden))
    {
        vm_profil_buchen(profil, &rahmen_stapel[letzte_tiefe], letzter_pc);
    }
    if (!erg.erfolgreich && erg.halt == NULL && tiefe >= 0)
    {
        // Nach einem Abbruch zählt der erste Fehler, und `prog` ist für einen aufgegebenen Faden vielleicht schon fort
        if (faden == NULL || !vm_lauf_abgebrochen(faden->lauf))
        {
            erg.fehler_stelle = vm_stelle(prog, &rahmen_stapel[tiefe]);
            for (g32 i = 0; i < SPF_BACKEND_AUFRUFER && i < tiefe; ++i)
            {
                erg.fehler_aufrufer[i] = vm_stelle(prog, &rahmen_stapel[tiefe - 1 - i]);
            }
        }
        if (inspektion != NULL)
        {
            ebene.tiefe = tiefe;
            inspektion->Fehler(inspektion->kontext, &ebene, erg.fehler_text);
        }
    }
    if (inspektion != NULL)
    {
        inspektion->Verlassen(inspektion->kontext, &ebene);
    }
    return erg;
}

SPF_backend_ergebnis_t
spf_vm_ebene_rufen(BIS_speicher_t* speicher, const SPF_vm_ebene_t* ebene, const SPF_vm_ruf_t* ruf)
{
    const vm_rückruf_kontext_t* k = ebene->kontext;
    const SPF_vm_rahmen_t* oben = &ebene->rahmen_stapel[ebene->tiefe];
    const SPF_vm_routine_t* r = bis_sf_element(&k->prog->routinen, (n64)oben->routine_id);
    g32 register_belegt = oben->reg_basis + r->register_anzahl;
    g32 rahmen_belegt = ebene->tiefe + 1;
    if (rahmen_belegt >= k->rahmen_kapazität)
    {
        return (SPF_backend_ergebnis_t){
            .fehler_text = bis_text("VM: Maximale Aufruftiefe (Stack-Overflow) überschritten") };
    }

    SPF_backend_optionen_t opt = *k->opt;
    opt.ergebnis_bytes = ruf->ergebnis_bytes;
    opt.inspektion = ruf->zuschauer;
    opt.ebene = (SPF_vm_ebene_t*)ebene;
    opt.werkbank = NULL;
    opt.fremd = opt.fremd != NULL ? opt.fremd : ruf->fremd;

    SPF_vm_wert_t* werte = (SPF_vm_wert_t*)speicher->Anfordern(
        speicher, ((g64)ruf->argument_anzahl + 1) * (g64)sizeof(SPF_vm_wert_t));
    memset(werte, 0, ((size_t)ruf->argument_anzahl + 1) * sizeof(SPF_vm_wert_t));
    for (g32 i = 0; i < ruf->argument_anzahl; ++i)
    {
        werte[i].n = ruf->argumente[i];
    }

    // Der Faden steht vielleicht mitten in einem mehrteiligen `#ausgabe`, oder ein anderer, der auch steht
    w32 ausgabe_vorher = false;
    if (k->faden != NULL)
    {
        ausgabe_vorher = k->faden->ausgabe_gesperrt;
        k->faden->ausgabe_gesperrt = true;
        k->faden->ausgabe_geliehen = true;
        k->faden->zusammengehalten += 1; // wer zusieht, hält eine Sperre dieses Fadens
    }
    n64 sp_vorher = *k->sp_zgr;
    n64 schritte = 0;
    SPF_backend_ergebnis_t erg = vm_routine_ausführen_kern(
        speicher, k->prog, ruf->routine_id, k->mem, k->mem_größe, k->sp_zgr, ruf->umgebung_adr,
        k->reg_stapel + register_belegt, k->rahmen_stapel + rahmen_belegt, SPF_VM_OHNE_SCHRITTGRENZE, &schritte,
        &opt, k->faden, k->bereiche, werte, ruf->argument_anzahl,
        k->reg_kapazität - register_belegt, k->rahmen_kapazität - rahmen_belegt, NULL);
    *k->sp_zgr = sp_vorher;
    if (k->faden != NULL)
    {
        k->faden->ausgabe_gesperrt = ausgabe_vorher;
        k->faden->ausgabe_geliehen = false;
        k->faden->zusammengehalten -= 1;
    }
    return erg;
}

void
spf_vm_ebene_abbrechen(const SPF_vm_ebene_t* ebene)
{
    SPF_vm_faden_t* faden = ebene->kontext->faden;
    if (faden != NULL)
    {
        vm_lauf_fehler(faden->lauf, bis_text("VM: Abgebrochen"), (SPF_backend_stelle_t){0}, false);
    }
}

// Beginnt den Lauf in `halt` oder setzt ihn fort, wenn er wartet
static SPF_backend_ergebnis_t
vm_halt_ausführen(SPF_vm_halt_t* halt)
{
    SPF_backend_ergebnis_t erg = vm_routine_ausführen_kern(
        halt->speicher, halt->prog, halt->start_id,
        halt->mem, halt->mem_größe, &halt->sp, halt->standard_umg, halt->reg_stapel, halt->rahmen_stapel,
        halt->max_schritte, &halt->schritte, &halt->optionen, NULL,
        halt->hat_bereiche ? &halt->bereiche_speicher : NULL, NULL, 0,
        SPF_VM_REGISTER_STAPEL_GRÖSSE, SPF_VM_MAX_AUFRUF_TIEFE, halt);
    if (erg.halt == NULL)
    {
        erg.jit_routinen = vm_jit_anzahl(halt->optionen.jit);
        vm_jit_freigeben(halt->optionen.jit);
    }
    return erg;
}

// `fasern`: ob das Programm auch Fasern starten kann oder wie mit Fasern auf das Netz wartet
static w32
vm_hat_fäden(SPF_vm_programm_t* prog, w32* fasern)
{
    w32 erg = false;
    *fasern = false;
    for (n64 i = 0; i < bis_sf_anzahl(&prog->befehle); ++i)
    {
        SPF_ir_op_e op = ((SPF_vm_befehl_t*)bis_sf_element(&prog->befehle, i))->op;
        *fasern = *fasern || op == SPF_IR_OP_FASER_STARTEN || op == SPF_IR_OP_FASER_DIENST;
        erg = erg || op == SPF_IR_OP_FADEN_STARTEN || op == SPF_IR_OP_FADEN_WARTEN || op == SPF_IR_OP_FADEN_LOSLÖSEN ||
            op == SPF_IR_OP_FASER_STARTEN || op == SPF_IR_OP_FASER_DIENST;
    }
    return erg;
}

// Führt `__init` und die Startroutine im fertig belegten Speicher aus, ohne Fäden
static SPF_backend_ergebnis_t
vm_ohne_fäden_ausführen(
    BIS_speicher_t* speicher, SPF_vm_programm_t* prog, g32 start_id, n8* mem, n64 mem_größe, n64 sp, n64 standard_umg,
    n64 max_schritte, w32 mit_bereichen, SPF_backend_optionen_t optionen)
{
    SPF_vm_wert_t* reg_stapel = (SPF_vm_wert_t*)speicher->Anfordern(
        speicher, (g64)SPF_VM_REGISTER_STAPEL_GRÖSSE * (g64)sizeof(SPF_vm_wert_t));
    SPF_vm_rahmen_t* rahmen_stapel = (SPF_vm_rahmen_t*)speicher->Anfordern(
        speicher, (g64)SPF_VM_MAX_AUFRUF_TIEFE * (g64)sizeof(SPF_vm_rahmen_t));
    n64 schritte = 0;

    if (optionen.profil_faden != NULL)
    {
        // Abmelden muss er sich nicht: Die Uhr steht, bevor der Stapel verschwindet
        vm_profil_anmelden((SPF_vm_profil_t*)((n8*)optionen.profil_faden - offsetof(SPF_vm_profil_t, haupt)),
            optionen.profil_faden, rahmen_stapel);
    }

    optionen.jit = NULL;
    if (!optionen.ohne_jit)
    {
        optionen.jit = (SPF_vm_jit_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_vm_jit_t));
        vm_jit_init(optionen.jit, prog, mem, mem_größe, &optionen, false);
    }

    SPF_vm_bereiche_t bereiche_speicher = { .speicher = speicher };
    bis_sf_init(&bereiche_speicher.blöcke);
    SPF_vm_bereiche_t* bereiche = mit_bereichen ? &bereiche_speicher : NULL;

    // Globale Initialisierungen (__init) vor der Startroutine ausfuehren
    if (prog->init_routine_id != SPF_IR_ROUTINE_UNGÜLTIG && prog->init_routine_id != start_id)
    {
        SPF_backend_ergebnis_t init_erg = vm_routine_ausführen_kern(
            speicher, prog, prog->init_routine_id,
            mem, mem_größe, &sp, standard_umg, reg_stapel, rahmen_stapel,
            max_schritte, &schritte, &optionen, NULL, bereiche, NULL, 0,
            SPF_VM_REGISTER_STAPEL_GRÖSSE, SPF_VM_MAX_AUFRUF_TIEFE, NULL);
        if (!init_erg.erfolgreich)
        {
            init_erg.jit_routinen = vm_jit_anzahl(optionen.jit);
            vm_jit_freigeben(optionen.jit);
            return init_erg;
        }
    }

    if (optionen.anhaltbar)
    {
        SPF_vm_halt_t* halt = (SPF_vm_halt_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_vm_halt_t));
        *halt = (SPF_vm_halt_t){
            .speicher = speicher, .prog = prog, .start_id = start_id, .mem = mem, .mem_größe = mem_größe,
            .sp = sp, .standard_umg = standard_umg, .reg_stapel = reg_stapel, .rahmen_stapel = rahmen_stapel,
            .max_schritte = max_schritte, .schritte = schritte, .optionen = optionen,
            .bereiche_speicher = bereiche_speicher, .hat_bereiche = bereiche != NULL,
        };
        return vm_halt_ausführen(halt);
    }
    SPF_backend_ergebnis_t erg = vm_routine_ausführen_kern(
        speicher, prog, start_id,
        mem, mem_größe, &sp, standard_umg, reg_stapel, rahmen_stapel,
        max_schritte, &schritte, &optionen, NULL, bereiche, NULL, 0,
        SPF_VM_REGISTER_STAPEL_GRÖSSE, SPF_VM_MAX_AUFRUF_TIEFE, NULL);
    erg.jit_routinen = vm_jit_anzahl(optionen.jit);
    vm_jit_freigeben(optionen.jit);
    return erg;
}

SPF_backend_ergebnis_t
spf_vm_ausführen(
    BIS_speicher_t* speicher,
    void* artefakt,
    BIS_text_t start_routine,
    SPF_backend_optionen_t optionen)
{
    SPF_backend_ergebnis_t erg = {0};
    SPF_vm_programm_t* prog = (SPF_vm_programm_t*)artefakt;

    if (speicher == NULL || prog == NULL)
    {
        erg.erfolgreich = false;
        erg.fehler_text = bis_text("VM: Ungültiges Programm oder Speicher");
        return erg;
    }

    g32 start_id = prog->haupt_routine_id;
    if (start_routine.daten != NULL && start_routine.größe > 0)
    {
        SPF_vm_routine_t* r = (SPF_vm_routine_t*)bis_tabelle_suchen(prog->routinen_nach_name, start_routine);
        if (r != NULL)
        {
            start_id = r->id;
        }
        else
        {
            erg.erfolgreich = false;
            erg.fehler_text = bis_text("VM: Startroutine nicht gefunden");
            return erg;
        }
    }

    if (start_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        erg.erfolgreich = false;
        erg.fehler_text = bis_text("VM: Keine Startroutine vorhanden");
        return erg;
    }

    optionen.ebene = NULL;
    optionen.profil_faden = NULL;
    optionen.ohne_jit = optionen.ohne_jit || optionen.inspektion != NULL || optionen.datenrennen;

    // Nur wer wirklich einen Faden starten kann, bekommt einen Lauf mit Fäden: std/system.sss bringt über std/datei.sss
    // welche mit, und eine Werkbank geht darin nicht
    w32 mit_fasern = false;
    w32 mit_fäden = optionen.fremd != NULL && !optionen.fäden_verboten && bis_bs_hat_fäden() &&
        vm_hat_fäden(prog, &mit_fasern) &&
        spf_ir_fäden_erreichbar(speicher, prog->modul, start_id);

    // Ohne erreichbaren fremden Aufruf bleibt es beim geprüften Lauf
    if (optionen.fremd != NULL && spf_ir_fremd_erreichbar(speicher, prog->modul, start_id) == NULL)
    {
        optionen.fremd = NULL;
    }

    n64 max_schritte = optionen.max_schritte > 0 ? optionen.max_schritte : SPF_VM_STANDARD_MAX_SCHRITTE;
    n64 stapel_platz = optionen.speicher_größe > 0 ? optionen.speicher_größe : SPF_VM_STANDARD_SPEICHER_GRÖSSE;
    n64 mem_größe = prog->globale_bytes + stapel_platz;

    n64 text_bereich = vm_text_bereich(prog);
    prog->text_bereich = text_bereich;
    prog->bereich_texte = NULL;
    prog->code_bäume = NULL;
    mem_größe += text_bereich;
    n64 nachreichen = optionen.inspektion != NULL ? SPF_VM_NACHREICHEN_GRÖSSE : 0;
    prog->nachreichen_frei = prog->globale_bytes + text_bereich;
    prog->nachreichen_ende = prog->nachreichen_frei + nachreichen;
    mem_größe += nachreichen;

    SPF_vm_lauf_t* lauf = NULL;
    n8* mem = NULL;
    if (mit_fäden)
    {
        lauf = vm_lauf_erstellen(speicher, prog, optionen, NULL, mem_größe, max_schritte, mit_fasern, false);
        if (lauf == NULL)
        {
            erg.erfolgreich = false;
            erg.fehler_text = bis_text("VM: Kein Speicher für Fäden");
            return erg;
        }
        mem = lauf->mem;
        spf_fremd_vorbereiten(optionen.fremd);
    }
    else
    {
        n8* roh = (n8*)speicher->Anfordern(speicher, (g64)(mem_größe + SPF_VM_AUSRICHTUNG));
        // Schon genullt; hier noch einmal zu nullen würde jede Seite anfassen, auch die nie benutzten
        mem = roh + (SPF_VM_AUSRICHTUNG - (uintptr_t)roh % SPF_VM_AUSRICHTUNG) % SPF_VM_AUSRICHTUNG;
    }

    // VTable-Eintraege in den linearen Speicher schreiben
    for (n64 vi = 0; vi < bis_sf_anzahl(&prog->vtable_einträge); ++vi)
    {
        SPF_vm_vtable_init_t* ve = bis_sf_element(&prog->vtable_einträge, vi);
        if (ve->versatz + 8 <= mem_größe)
        {
            n64 wert = ve->ist_tabelle ? vm_tabellen_adresse(prog, mem, ve->id) : (n64)ve->id;
            memcpy(mem + ve->versatz, &wert, sizeof(wert));
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&prog->text_versätze); ++i)
    {
        vm_text_ablegen(
            mem, bis_sf_wert(&prog->text_versätze, i), prog->text_verbunde + i * 16, bis_sf_wert(&prog->texte, i));
    }

    // Der Textbereich und der Platz für Nachgereichtes liegen zwischen den globalen Daten und dem Stapel
    n64 sp = prog->nachreichen_ende;
    n64 umg_größe = prog->umgebung_größe > 0 ? (n64)prog->umgebung_größe : 64;
    n64 standard_umg_adr = vm_ausrichten(sp, 8);
    sp = vm_ausrichten(standard_umg_adr + umg_größe, 16);
    n64 standard_umg = vm_adresse(mem, standard_umg_adr);

    SPF_vm_profil_t* profil = NULL;
    w32 aufgegeben = false;
    if (optionen.profil != NULL)
    {
        *optionen.profil = (SPF_profil_t){0};
        profil = prog->modul != NULL && prog->modul->profil && optionen.inspektion == NULL
            ? vm_profil_starten(prog) : NULL;
        if (profil == NULL)
        {
            if (lauf != NULL)
            {
                vm_lauf_abschließen(lauf, false);
            }
            erg.erfolgreich = false;
            erg.fehler_text = bis_text("VM: Das Profil lässt sich hier nicht messen");
            return erg;
        }
    }

    if (lauf != NULL)
    {
        lauf->profil = profil;
        lauf->aufgegeben = &aufgegeben;
        erg = vm_lauf_ausführen(lauf, start_id, sp, standard_umg, NULL);
    }
    else
    {
        optionen.profil_faden = profil != NULL ? &profil->haupt : NULL;
        erg = vm_ohne_fäden_ausführen(
            speicher, prog, start_id, mem, mem_größe, sp, standard_umg, max_schritte, text_bereich > 0, optionen);
    }
    if (profil != NULL)
    {
        vm_profil_beenden(speicher, profil, optionen.profil, aufgegeben);
    }
    return erg;
}

SPF_backend_ergebnis_t
spf_vm_fortsetzen(SPF_vm_halt_t* halt, n64 wert)
{
    if (halt == NULL || !halt->wartet)
    {
        SPF_backend_ergebnis_t erg = { .fehler_text = bis_text("VM: Der Lauf wartet auf nichts") };
        return erg;
    }
    halt->ergebnis = (SPF_vm_wert_t){ .q = { 0, 0 } };
    if (halt->rückgabe_typ != SPF_IR_TYP_EINHEIT)
    {
        SPF_vm_wert_t roh = { .n = wert };
        halt->ergebnis = vm_wert_wandeln(roh, SPF_IR_TYP_N64, halt->rückgabe_typ);
    }
    return vm_halt_ausführen(halt);
}

// Startet eine Routine mit höchstens einem Argument (Fadenroutinen, Hauptroutine) auf frischem Stand
static SPF_backend_ergebnis_t
vm_routine_ausführen_intern(
    BIS_speicher_t* speicher,
    SPF_vm_programm_t* prog,
    g32 start_routine_id,
    n8* mem,
    n64 mem_größe,
    n64* sp_zgr,
    n64 standard_umgebung_adr,
    SPF_vm_wert_t* reg_stapel,
    SPF_vm_rahmen_t* rahmen_stapel,
    n64 max_schritte,
    n64* schritte_zgr,
    SPF_backend_optionen_t* opt,
    SPF_vm_faden_t* faden,
    const SPF_vm_wert_t* argument)
{
    return vm_routine_ausführen_kern(
        speicher, prog, start_routine_id, mem, mem_größe, sp_zgr, standard_umgebung_adr, reg_stapel,
        rahmen_stapel, max_schritte, schritte_zgr, opt, faden, vm_faden_bereiche(faden), argument, argument != NULL ? 1 : 0,
        SPF_VM_REGISTER_STAPEL_GRÖSSE, SPF_VM_MAX_AUFRUF_TIEFE, NULL);
}

#include "spf/vm_sitzung.c"

SPF_backend_t
spf_vm_backend(void)
{
    SPF_backend_t erg = {
        .name = bis_text("SSS-Bytecode-VM"),
        .Übersetzen = spf_vm_übersetzen,
        .Ausführen = spf_vm_ausführen,
    };
    return erg;
}
