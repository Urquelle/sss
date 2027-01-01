// Beispiel für ein Backend, das eine Objektdatei liefert: Es übersetzt die IR nach C, und Clang macht daraus Maschinencode.
//
//     clang -shared -fexec-charset=utf-8 -Iq/erw -o clang.dll d/erweiterungen/clang.c     (Linux: -fPIC, clang.so)
//     sss --erweiterungen . --backend clang -o programm.exe programm.sss
//
// `-c` und `--bib` gehen auch. Es kann kein `--inspektion`; braucht ein Programm das, meldet es der Ersteller vorher.
//
// Mit -DSSS_CLANG_WEB gebaut (als web.dll), liefert es für `--ziel web` das erzeugte C selbst. s/web_bauen.mjs übersetzt es
// samt Laufzeit (q/rt/sss_rt_web.c) nach WebAssembly. Dort hat C nur 32 Bit breite Zeiger; die Zahlen `Z` und alles, was im
// Speicher steht, bleiben 64 Bit breit. Mit -DTEILE=8 -DTEIL=0 bis 7 entstehen acht Objektdateien, die zusammengehören: So
// übersetzt ein großes Programm auf mehreren Kernen.
//
// So sieht das erzeugte C aus: Jeder Wert der IR ist eine Variable `v3`, jeder Block eine Sprungmarke `b1`, jede Routine eine
// Funktion `f7`. Die umgebung ist ihr letzter Parameter `u`: Dort stört sie auch dann nicht, wenn über einen Routinenwert
// in Wahrheit eine Funktion aus C gerufen wird. Zeiger sind Zahlen (`Z`), das spart fast alle Umwandlungen.
#define _CRT_SECURE_NO_WARNINGS // Windows: fopen und Verwandte sind hier recht
#include "sss_erweiterung.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32)
#include <process.h>
#include <windows.h>
#else
#include <sys/wait.h>
#include <unistd.h>
#endif

#define TEXT_AUS(s) ((SSS_text_t){ (s), (int64_t)strlen(s) })
#define ARENA_AB 4096 // so große Verbunde liegen nicht auf dem Stapel

// Rechnungen von sss_rt_128_versuchen (sss_laufzeit.h)
enum { MAL_128 = 2, DIV_128 = 3, MOD_128 = 4 };

typedef struct bau_t
{
    const SSS_ersteller_t* e;
    SSS_lauf_t* lauf;
    SSS_programm_t p;
    char* c; // das erzeugte Programm
    size_t länge;
    size_t platz;
    int voll;
    int fasern; // das Programm startet Fasern (std/faser)
} bau_t;

// Eine Routine, während sie entsteht
typedef struct routine_t
{
    int64_t nummer;
    SSS_routine_t r;
    int arena;   // eine ihrer ALLOKA liegt in der Arena der Laufzeit
    int platz;   // sie liefert ihren Verbund in einem eigenen Platz, nicht als Adresse einer ALLOKA
    unsigned char* geliefert; // je Wert, ob ihn die Routine liefern kann (WERT_GELIEFERT); NULL: keinen
    int ergebnis; // sie fragt mit ERGEBNIS nach Rückgaben
} routine_t;

static void
schreib(bau_t* b, const char* format, ...)
{
    for (;;)
    {
        va_list liste;
        va_start(liste, format);
        size_t frei = b->platz - b->länge;
        int n = b->voll ? -1 : vsnprintf(b->c != NULL ? b->c + b->länge : NULL, frei, format, liste);
        va_end(liste);
        if (n < 0)
        {
            return;
        }
        if ((size_t)n < frei)
        {
            b->länge += (size_t)n;
            return;
        }
        size_t platz = (b->platz + (size_t)n + 1) * 2;
        char* neu = realloc(b->c, platz);
        if (neu == NULL)
        {
            b->voll = 1;
            return;
        }
        b->c = neu;
        b->platz = platz;
    }
}

// --- Was am Anfang jedes Programms steht ---

static const char vorspann[] =
    "typedef signed char G8; typedef short G16; typedef int G32; typedef __INT64_TYPE__ G64;\n"
    "typedef unsigned char N8; typedef unsigned short N16; typedef unsigned N32; typedef __UINT64_TYPE__ N64;\n"
    "typedef __int128 G128; typedef unsigned __int128 N128;\n"
    "typedef float D32; typedef double D64; typedef N8 B; typedef N64 Z;\n"
    "#define BÜNDEL(T, N) typedef T T##X##N __attribute__((vector_size(16)));\n"
    "BÜNDEL(G8, 16) BÜNDEL(G16, 8) BÜNDEL(G32, 4) BÜNDEL(G64, 2) BÜNDEL(D32, 4) BÜNDEL(D64, 2)\n"
    "BÜNDEL(N8, 16) BÜNDEL(N16, 8) BÜNDEL(N32, 4) BÜNDEL(N64, 2)\n"
    "typedef struct { const char* daten; G64 bytes; } Text;\n"
    "typedef struct { G64 umgebung; const char* const* daten; const G64* bytes; G64 anzahl; void (*init)(void*); } Modul;\n"
    // Schablonen, die C als Wert liefert, nach Registern: 1 ganze Zahl, 2 Kommazahl
    "typedef struct { G64 a; } R10; typedef struct { D64 a; } R20; typedef struct { G64 a, b; } R11;\n"
    "typedef struct { G64 a; D64 b; } R12; typedef struct { D64 a; G64 b; } R21; typedef struct { D64 a, b; } R22;\n"
    // 8 Bytes, die unter Linux nie in ein Register kommen, weil `b` schief liegt: ein Stück einer großen Schablone
    "typedef struct __attribute__((packed)) { N8 a; N32 b; N8 c[3]; } Stapel;\n"
    // Adressen sind nicht immer ausgerichtet, und derselbe Platz wird mit verschiedenen Typen gelesen
    "#define AN(T, x) (((struct __attribute__((packed, may_alias)) { T w; }*)(x))->w)\n"
    "#define P(x) ((void*)(x))\n"
    "#define ENDET __attribute__((noreturn))\n"
    "void sss_rt_panik_grund(G64) ENDET; void sss_rt_panik_ende(void) ENDET;\n"
    "void sss_rt_panik(G64) ENDET; void sss_rt_panik_text(const void*) ENDET;\n"
    "void sss_rt_init(G64, const char* const*, const G64*, G64); void sss_rt_modul_bereit(void);\n"
    "void* sss_rt_alloka(G64); G64 sss_rt_marke_laden(void); void sss_rt_marke_setzen(G64);\n"
    "void* sss_rt_umgebung_laden(void); void sss_rt_umgebung_merken(void*);\n"
    "void sss_rt_fremd_anfang(void); void sss_rt_fremd_ende(void); void sss_rt_callback_verlassen(void);\n"
    "extern G32 sss_rt_faser_bitte; void sss_rt_faser_unterbrechen(void);\n"
    "void* sss_rt_callback_betreten(void); void* sss_rt_export_betreten(const Modul*);\n"
    "void sss_rt_kopieren(void*, const void*, G64); void sss_rt_nullen(void*, const void*, G64);\n"
    "void sss_rt_speicher_setzen(void*, G64, G64); G64 sss_rt_speicher_vergleichen(const void*, const void*, G64);\n"
    "G64 sss_rt_text_vergleich(const void*, const void*); void sss_rt_protokoll_zeile(const void*, const void*);\n"
    "void sss_rt_leck_melden(G64, G64); G64 sss_rt_prozessor_kann(G64);\n"
    "void sss_rt_faden_vorbereiten(G64); G64 sss_rt_faden_starten(void*, void*, N64, const void*);\n"
    "void sss_rt_faden_warten(G64); void sss_rt_faden_loslösen(G64);\n"
    "G64 sss_rt_faser_starten(void*, void*, N64, const void*); void sss_rt_faser_nachgeben(void);\n"
    "G64 sss_rt_adresse_warten(const void*, G64, G64); void sss_rt_adresse_wecken(const void*, G64);\n"
    "G64 sss_rt_faser_dienst(G64, G64);\n"
    "void sss_rt_ausgabe_anfang(void); void sss_rt_ausgabe_ende(void);\n"
    "void sss_rt_ausgabe_ganz(G64); void sss_rt_ausgabe_teil_ganz(G64);\n"
    "void sss_rt_ausgabe_nat(N64); void sss_rt_ausgabe_teil_nat(N64);\n"
    "void sss_rt_ausgabe_bool(G64); void sss_rt_ausgabe_teil_bool(G64);\n"
    "void sss_rt_ausgabe_d32(D64); void sss_rt_ausgabe_teil_d32(D64);\n"
    "void sss_rt_ausgabe_dezimal(D64); void sss_rt_ausgabe_teil_d64(D64);\n"
    "void sss_rt_ausgabe_text(const void*); void sss_rt_ausgabe_teil_text(const void*);\n"
    "void sss_rt_ausgabe_roh_text(const void*); void sss_rt_roh_ausgabe(const N8*); void sss_rt_dezimal_bytes(N8*);\n"
    // Clang riefe für diese Rechnungen eine eigene Hilfsbibliothek, die es unter Windows nicht gibt
    "G64 sss_rt_128_versuchen(G64, void*, const void*, const void*);\n"
    "D64 sss_rt_128_nach_d64(const void*, G64); void sss_rt_128_von_d64(G64, void*, G64);\n"
    "void sss_rt_ausgabe_128(const void*, G64); void sss_rt_ausgabe_teil_128(const void*, G64);\n"
    // Mehrere Rückgabewerte gehen hier durch, ab 16 obere Hälften; der Rufer holt sie gleich nach dem Aufruf ab
    "#if TEIL == 0\nLOKAL _Thread_local Z erg[32];\n#else\nextern _Thread_local Z erg[32];\n#endif\n"
    "Z sss_rt_web_rufen(const char*, const char*, const Z*, G64); G64 sss_rt_web_argumente(char*, G64);\n" // nur mit SSS_ZIEL_WEB
    "static inline Z bits_D64(D64 x) { Z z; __builtin_memcpy(&z, &x, 8); return z; }\n"
    "static inline Z bits_D32(D32 x) { N32 z; __builtin_memcpy(&z, &x, 4); return z; }\n"
    "static inline D64 aus_D64(Z z) { D64 x; __builtin_memcpy(&x, &z, 8); return x; }\n"
    "static inline D32 aus_D32(Z z) { N32 n = (N32)z; D32 x; __builtin_memcpy(&x, &n, 4); return x; }\n"
    "static inline Stapel stapel(Z z) { Stapel s; __builtin_memcpy(&s, &z, 8); return s; }\n"
    // C lässt offen, was aus zu großen Kommazahlen wird; SSS nicht
    "static inline G64 ganz(D64 x) { return x >= -0x1p63 && x < 0x1p63 ? (G64)x : -0x7fffffffffffffffLL - 1; }\n";

static const char* const mathe[] = { "wurzel", "sin", "kos", "tan", "asin", "akos", "atan", "exp", "log", "log2", "log10",
    "boden", "decke", "runde", "abs", "atan2", "potenz" };

static const char*
typ(uint32_t t)
{
    switch (t)
    {
        case SSS_TYP_BOOL: return "B";
        case SSS_TYP_G8: return "G8";
        case SSS_TYP_G16: return "G16";
        case SSS_TYP_G32: return "G32";
        case SSS_TYP_G64: return "G64";
        case SSS_TYP_N8: return "N8";
        case SSS_TYP_N16: return "N16";
        case SSS_TYP_N32: return "N32";
        case SSS_TYP_N64: return "N64";
        case SSS_TYP_D32: return "D32";
        case SSS_TYP_D64: return "D64";
        case SSS_TYP_ZEIGER:
        case SSS_TYP_TEXT: return "Z";
        case SSS_TYP_G128: return "G128";
        case SSS_TYP_N128: return "N128";
        case SSS_TYP_G8X16: return "G8X16";
        case SSS_TYP_G16X8: return "G16X8";
        case SSS_TYP_G32X4: return "G32X4";
        case SSS_TYP_G64X2: return "G64X2";
        case SSS_TYP_N8X16: return "N8X16";
        case SSS_TYP_N16X8: return "N16X8";
        case SSS_TYP_N32X4: return "N32X4";
        case SSS_TYP_N64X2: return "N64X2";
        case SSS_TYP_D32X4: return "D32X4";
        case SSS_TYP_D64X2: return "D64X2";
        default: return "void";
    }
}

static int
ist_dezimal(uint32_t t)
{
    return t == SSS_TYP_D32 || t == SSS_TYP_D64;
}

static int
ist_128(uint32_t t)
{
    return t == SSS_TYP_G128 || t == SSS_TYP_N128;
}

static int
ist_ganz(uint32_t t)
{
    return (t >= SSS_TYP_G8 && t <= SSS_TYP_N64) || ist_128(t);
}

static int
ist_bündel(uint32_t t)
{
    return t >= SSS_TYP_G8X16 && t <= SSS_TYP_D64X2;
}

// Der Typ einer Bahn: Die Bündel stehen in der Reihenfolge der Zahlentypen
static uint32_t
bahn(uint32_t t)
{
    return t - SSS_TYP_G8X16 + SSS_TYP_G8;
}

static int
bahnen(uint32_t t)
{
    static const int anzahl[] = { 16, 8, 4, 2, 16, 8, 4, 2, 4, 2 };
    return anzahl[t - SSS_TYP_G8X16];
}

// So wird verglichen und geschoben: auf 64 Bit erweitert
static const char*
breit(uint32_t t)
{
    return ist_128(t) ? typ(t) : t >= SSS_TYP_G8 && t <= SSS_TYP_G64 ? "G64" : "N64";
}

// --- Routinen ---

static void
rückgabetyp(bau_t* b, const SSS_routine_t* r)
{
    if (r->register1 != 0) schreib(b, "R%u%u", (unsigned)r->register1, (unsigned)r->register2);
    else schreib(b, "%s", typ(r->rückgabe));
}

static const char*
parametertyp(bau_t* b, int64_t nummer, int64_t index)
{
    return b->e->ParameterMerkmale(b->lauf, nummer, index) & SSS_PARAMETER_STAPEL ? "Stapel"
        : typ(b->e->ParameterTyp(b->lauf, nummer, index));
}

// `G64 f3(G32 p0, Z p1, Z u)`; mit `art` 'c' oder 'x' der Einstieg für C, ohne umgebung
static void
kopf(bau_t* b, int64_t nummer, const SSS_routine_t* r, char art)
{
    rückgabetyp(b, r);
    schreib(b, " %c%lld(", art, (long long)nummer);
    for (int64_t i = 0; i < r->parameter; ++i)
    {
        schreib(b, "%s%s p%lld", i > 0 ? ", " : "", parametertyp(b, nummer, i), (long long)i);
    }
    schreib(b, "%s", art == 'f' ? (r->parameter > 0 ? ", Z u)" : "Z u)")
        : r->merkmale & SSS_ROUTINE_VARIADISCH ? (r->parameter > 0 ? ", ...)" : "...)") : r->parameter > 0 ? ")" : "void)");
}

// Die Typen dazu, für den Aufruf über eine Adresse
static void
zeigertyp(bau_t* b, int64_t nummer, const SSS_routine_t* r)
{
    schreib(b, "(");
    rückgabetyp(b, r);
    schreib(b, "(*)(");
    for (int64_t i = 0; i < r->parameter; ++i)
    {
        schreib(b, "%s%s", i > 0 ? ", " : "", parametertyp(b, nummer, i));
    }
    schreib(b, "%s))", r->merkmale & SSS_ROUTINE_VARIADISCH ? ", ..." : r->parameter == 0 ? "void" : "");
}

static void
falle(bau_t* b, const SSS_befehl_t* a, int grund)
{
    if (a->panik_routine >= 0)
    {
        schreib(b, "{ f%lld(%d, u); sss_rt_panik_ende(); }", (long long)a->panik_routine, grund);
    }
    else
    {
        schreib(b, "sss_rt_panik_grund(%d);", grund);
    }
}

static void
nicht_null(bau_t* b, const SSS_befehl_t* a, int64_t wert)
{
    schreib(b, "if (v%lld == 0) ", (long long)wert);
    falle(b, a, 5);
    schreib(b, " ");
}

// Alle Parameter des Blocks bekommen ihre Werte zugleich
static void
springen(bau_t* b, const routine_t* f, int64_t block, int64_t index, int64_t ziel, int64_t ab)
{
    schreib(b, "{ ");
    int64_t anzahl = 0;
    for (int64_t w; (w = b->e->Blockparameter(b->lauf, f->nummer, ziel, anzahl)) >= 0; ++anzahl)
    {
        schreib(b, "%s t%lld = v%lld; ", typ(b->e->WertTyp(b->lauf, f->nummer, w)), (long long)anzahl,
            (long long)b->e->Argument(b->lauf, f->nummer, block, index, ab + anzahl));
    }
    for (int64_t i = 0; i < anzahl; ++i)
    {
        schreib(b, "v%lld = t%lld; ", (long long)b->e->Blockparameter(b->lauf, f->nummer, ziel, i), (long long)i);
    }
    // Ein Sprung zurück ist eine Schleife. Ein Signal dürfte die Faser hier nicht unterbrechen, denn Clang hält Adressen von
    // `platz` und `erg`, und die gehören dem Faden
    if (b->fasern && ziel <= block) schreib(b, "UNTERBRECHEN ");
    schreib(b, "goto b%lld; }", (long long)ziel);
}

static void
ergebnis_ablegen(bau_t* b, const routine_t* f, int64_t k, int64_t wert)
{
    uint32_t t = b->e->WertTyp(b->lauf, f->nummer, wert);
    if (ist_bündel(t))
    {
        schreib(b, "erg[%lld] = ((N64X2)v%lld)[0]; erg[%lld] = ((N64X2)v%lld)[1]; ", (long long)k, (long long)wert,
            (long long)k + 16, (long long)wert);
        return;
    }
    schreib(b, ist_dezimal(t) ? "erg[%lld] = bits_%s(v%lld); " : "erg[%lld] = (Z)(%s)v%lld; ", (long long)k, typ(t), (long long)wert);
    if (ist_128(t))
    {
        schreib(b, "erg[%lld] = (Z)(v%lld >> 64); ", (long long)k + 16, (long long)wert);
    }
}

// Im Erkunder gibt es nur die Bibliotheken »c« und »erkunder«, und beide stellt die Laufzeit: Sie sucht die Routine nach ihrem
// Namen und nimmt jedes Argument in 64 Bit
static void
web_ruf(bau_t* b, const SSS_routine_t* ziel)
{
    SSS_text_t bibliothek = b->e->Bibliothek(b->lauf, ziel->bibliothek);
    schreib(b, "sss_rt_web_rufen(\"%.*s\", \"%.*s\", a, sizeof(a) / 8 - 1)", (int)bibliothek.größe, bibliothek.daten,
        (int)ziel->symbol.größe, ziel->symbol.daten);
}

static void
web_wert(bau_t* b, uint32_t t, char art, long long nummer)
{
    schreib(b, ist_dezimal(t) ? "bits_%s(%c%lld), " : "(Z)(%s)%c%lld, ", typ(t), art, nummer);
}

static void
web_aufruf(bau_t* b, const routine_t* f, int64_t block, int64_t index, const SSS_befehl_t* a, const SSS_routine_t* ziel)
{
    schreib(b, "{ Z a[] = { ");
    for (int64_t k = 0; k < a->argumente; ++k)
    {
        int64_t w = b->e->Argument(b->lauf, f->nummer, block, index, k);
        web_wert(b, b->e->WertTyp(b->lauf, f->nummer, w), 'v', (long long)w);
    }
    schreib(b, "0 }; ");
    if (a->ziel >= 0)
    {
        uint32_t t = b->e->WertTyp(b->lauf, f->nummer, a->ziel);
        schreib(b, ist_dezimal(t) ? "v%lld = aus_%s(" : "v%lld = (%s)(", (long long)a->ziel, typ(t));
    }
    web_ruf(b, ziel);
    schreib(b, "%s; }", a->ziel >= 0 ? ")" : "");
    if (f->ergebnis && a->ziel >= 0)
    {
        schreib(b, " ");
        ergebnis_ablegen(b, f, 0, a->ziel);
    }
}

// Ihre Adresse als Routinenwert. WebAssembly bricht bei einem indirekten Aufruf ab, wenn die Signatur nicht genau stimmt;
// darum nimmt sie die umgebung wie eine Routine aus SSS
static void
web_hülle(bau_t* b, int64_t nummer, const SSS_routine_t* r)
{
    schreib(b, "static ");
    kopf(b, nummer, r, 'f');
    schreib(b, " { Z a[] = { ");
    for (int64_t i = 0; i < r->parameter; ++i)
    {
        web_wert(b, b->e->ParameterTyp(b->lauf, nummer, i), 'p', (long long)i);
    }
    schreib(b, "0 }; ");
    if (r->rückgabe != SSS_TYP_EINHEIT) schreib(b, ist_dezimal(r->rückgabe) ? "return aus_%s(" : "return (%s)(", typ(r->rückgabe));
    web_ruf(b, r);
    schreib(b, "%s; }\n", r->rückgabe != SSS_TYP_EINHEIT ? ")" : "");
}

// Die Adresse von errno gehört dem Faden; bis zu ihrer Benutzung darf die Faser ihn nicht wechseln
static int
ist_fehlerstelle(const SSS_routine_t* r)
{
    static const char* const namen[] = { "_errno", "__errno_location" };
    for (size_t i = 0; i < sizeof(namen) / sizeof(namen[0]); ++i)
    {
        if ((size_t)r->symbol.größe == strlen(namen[i]) && memcmp(r->symbol.daten, namen[i], strlen(namen[i])) == 0) return 1;
    }
    return 0;
}

static void
aufruf(bau_t* b, const routine_t* f, int64_t block, int64_t index, const SSS_befehl_t* a)
{
    SSS_routine_t ziel = {0};
    int fremd = 0;
    if (a->art == SSS_BEFEHL_AUFRUF)
    {
        b->e->Routine(b->lauf, a->zahl, &ziel);
        fremd = (ziel.merkmale & SSS_ROUTINE_FREMD) != 0;
    }
    if (fremd && b->p.ziel == SSS_ZIEL_WEB && (ziel.merkmale & SSS_ROUTINE_ZEIGER) == 0)
    {
        web_aufruf(b, f, block, index, a, &ziel);
        return;
    }
    if (a->art == SSS_BEFEHL_AUFRUF_INDIREKT || ziel.merkmale & SSS_ROUTINE_ZEIGER)
    {
        nicht_null(b, a, a->links);
    }
    // Steckt der Aufruf in C fest, bekommt ein anderer Faden die übrigen Fasern
    int überwacht = fremd && b->fasern && b->p.ziel != SSS_ZIEL_WEB && !ist_fehlerstelle(&ziel);
    if (überwacht) schreib(b, "sss_rt_fremd_anfang(); ");
    // Kommt eine Schablone zurück, ist das letzte Argument nicht für C, sondern die Adresse für sie
    int schablone = ziel.register1 != 0;
    int64_t argumente = a->argumente - schablone;
    if (schablone)
    {
        schreib(b, "{ ");
        rückgabetyp(b, &ziel);
        schreib(b, " s = ");
    }
    else if (a->ziel >= 0)
    {
        schreib(b, "v%lld = (%s)", (long long)a->ziel, typ(b->e->WertTyp(b->lauf, f->nummer, a->ziel)));
    }
    if (a->art == SSS_BEFEHL_AUFRUF_INDIREKT)
    {
        schreib(b, "((%s(*)(", typ(a->typ));
        for (int64_t k = 0; k < a->argumente; ++k)
        {
            schreib(b, "%s, ", typ(b->e->WertTyp(b->lauf, f->nummer, b->e->Argument(b->lauf, f->nummer, block, index, k))));
        }
        schreib(b, "Z))v%lld)(", (long long)a->links);
    }
    else if (ziel.merkmale & SSS_ROUTINE_ZEIGER)
    {
        schreib(b, "(");
        zeigertyp(b, a->zahl, &ziel);
        schreib(b, "v%lld)(", (long long)a->links);
    }
    else
    {
        schreib(b, "%c%lld(", fremd ? 'x' : 'f', (long long)a->zahl);
    }
    for (int64_t k = 0; k < argumente; ++k)
    {
        int64_t w = b->e->Argument(b->lauf, f->nummer, block, index, k);
        uint32_t t = b->e->WertTyp(b->lauf, f->nummer, w);
        int stapel = fremd && (b->e->ParameterMerkmale(b->lauf, a->zahl, k) & SSS_PARAMETER_STAPEL) != 0;
        schreib(b, k > 0 ? ", " : "");
        if (stapel && ist_dezimal(t)) schreib(b, "stapel(bits_%s(v%lld))", typ(t), (long long)w);
        else if (stapel) schreib(b, "stapel(v%lld)", (long long)w);
        else schreib(b, "v%lld", (long long)w);
    }
    schreib(b, "%s", fremd ? ");" : argumente > 0 ? ", u);" : "u);");
    if (schablone)
    {
        schreib(b, " __builtin_memcpy(P(v%lld), &s, sizeof(s)); }",
            (long long)b->e->Argument(b->lauf, f->nummer, block, index, argumente));
    }
    if (überwacht) schreib(b, " sss_rt_fremd_ende();");
    if (f->ergebnis && a->ziel >= 0)
    {
        schreib(b, " ");
        ergebnis_ablegen(b, f, 0, a->ziel);
    }
}

// --- Welche ALLOKA in die Arena müssen ---

#define WERT_GELIEFERT 1    // er kann eine Rückgabe sein
#define WERT_AUS_DER_HAND 2 // andere kennen die Adresse: gespeichert, übergeben oder über eine Blockgrenze gereicht

static int
in_arena(const routine_t* f, const SSS_befehl_t* alloka)
{
    return alloka->zahl > ARENA_AB || (f->geliefert != NULL && f->geliefert[alloka->ziel] & WERT_GELIEFERT);
}

// Setzt `merkmal` für eine Adresse und liefert, ob das neu war
static int
merken(bau_t* b, const routine_t* f, int64_t wert, int merkmal)
{
    if (wert < 0 || (f->geliefert[wert] & merkmal) == merkmal)
    {
        return 0;
    }
    uint32_t t = b->e->WertTyp(b->lauf, f->nummer, wert);
    if (t != SSS_TYP_ZEIGER && t != SSS_TYP_TEXT)
    {
        return 0;
    }
    f->geliefert[wert] |= (unsigned char)merkmal;
    return 1;
}

// Die Argumente eines Sprungs: Was an einen gelieferten Blockparameter geht, wird geliefert
static int
sprung_merken(bau_t* b, const routine_t* f, int64_t block, int64_t index, int64_t ziel, int64_t ab, int64_t anzahl)
{
    int neu = 0;
    for (int64_t k = 0; k < anzahl; ++k)
    {
        int64_t w = b->e->Argument(b->lauf, f->nummer, block, index, ab + k);
        int64_t parameter = b->e->Blockparameter(b->lauf, f->nummer, ziel, k);
        int geliefert = parameter >= 0 && f->geliefert[parameter] & WERT_GELIEFERT;
        neu |= merken(b, f, w, WERT_AUS_DER_HAND | (geliefert ? WERT_GELIEFERT : 0));
    }
    return neu;
}

// Ein Durchgang rückwärts über alle Befehle, weil Werte meist vor ihrer Nutzung entstehen. `fremd`: Eine Rückgabe kommt aus
// einem Aufruf oder dem Speicher und kann jede Adresse sein, die andere kennen
static int
gelieferte_verfolgen(bau_t* b, const routine_t* f, int* fremd)
{
    int neu = 0;
    for (int64_t i = f->r.blöcke; i-- > 0;)
    {
        for (int64_t k = b->e->Befehlszahl(b->lauf, f->nummer, i); k-- > 0;)
        {
            SSS_befehl_t a;
            b->e->Befehl(b->lauf, f->nummer, i, k, &a);
            int geliefert = a.ziel >= 0 && f->geliefert[a.ziel] & WERT_GELIEFERT;
            switch (a.art)
            {
                case SSS_BEFEHL_ALLOKA:
                case SSS_BEFEHL_PARAMETER:
                case SSS_BEFEHL_KONST_TEXT:
                case SSS_BEFEHL_KONST_NICHTS:
                case SSS_BEFEHL_GLOBAL_ADRESSE:
                case SSS_BEFEHL_VTABLE_ADRESSE:
                case SSS_BEFEHL_ROUTINE_ADRESSE:
                case SSS_BEFEHL_RÜCKRUF_ADRESSE:
                case SSS_BEFEHL_NULLEN:
                case SSS_BEFEHL_KOPIEREN:
                case SSS_BEFEHL_SPEICHER_KOPIEREN:
                case SSS_BEFEHL_SPEICHER_SETZEN:
                case SSS_BEFEHL_SPEICHER_VERGLEICHEN:
                case SSS_BEFEHL_TEXT_VERGLEICHEN: break;
                case SSS_BEFEHL_KOPIE:
                case SSS_BEFEHL_ADRESSE_VERSATZ:
                case SSS_BEFEHL_ADRESSE_INDEX:
                    if (a.ziel >= 0 && f->geliefert[a.ziel] != 0) neu |= merken(b, f, a.links, f->geliefert[a.ziel]);
                    break;
                case SSS_BEFEHL_LADEN: *fremd |= geliefert; break;
                case SSS_BEFEHL_SPEICHERN: neu |= merken(b, f, a.rechts, WERT_AUS_DER_HAND); break;
                case SSS_BEFEHL_SPRUNG: neu |= sprung_merken(b, f, i, k, a.dann_block, 0, a.argumente); break;
                case SSS_BEFEHL_VERZWEIGUNG:
                    neu |= sprung_merken(b, f, i, k, a.dann_block, 0, a.argumente);
                    neu |= sprung_merken(b, f, i, k, a.sonst_block, a.argumente, a.sonst_argumente);
                    break;
                case SSS_BEFEHL_RÜCKGABE:
                    neu |= merken(b, f, a.links, WERT_GELIEFERT);
                    for (int64_t j = 0; j < a.argumente; ++j)
                    {
                        neu |= merken(b, f, b->e->Argument(b->lauf, f->nummer, i, k, j), WERT_GELIEFERT);
                    }
                    break;
                default:
                    *fremd |= geliefert;
                    neu |= merken(b, f, a.links, WERT_AUS_DER_HAND);
                    neu |= merken(b, f, a.rechts, WERT_AUS_DER_HAND);
                    for (int64_t j = 0; j < a.argumente; ++j)
                    {
                        neu |= merken(b, f, b->e->Argument(b->lauf, f->nummer, i, k, j), WERT_AUS_DER_HAND);
                    }
                    break;
            }
        }
    }
    return neu;
}

// Ein Verbund auf dem Stapel von C wäre nach der Rückkehr fort. Kann die Routine seine Adresse liefern, liegt er darum in der
// Arena, wo er lange genug hält; alle anderen dürfen auf den Stapel, und Clang spart dort meist auch das Nullen.
// So entscheidet auch das eingebaute Backend (aw_rückgaben_suchen in q/spf/x64_auswahl.c)
static void
gelieferte_suchen(bau_t* b, routine_t* f)
{
    f->geliefert = calloc((size_t)f->r.werte + 1, 1);
    if (f->geliefert == NULL)
    {
        b->voll = 1;
        return;
    }
    int fremd = 0;
    while (gelieferte_verfolgen(b, f, &fremd)) {}
    for (int64_t w = 0; fremd && w < f->r.werte; ++w)
    {
        if (f->geliefert[w] & WERT_AUS_DER_HAND) f->geliefert[w] |= WERT_GELIEFERT;
    }
}

static void
rückgabe(bau_t* b, const routine_t* f, int64_t block, int64_t index, const SSS_befehl_t* a)
{
    int64_t erster = a->argumente > 0 ? b->e->Argument(b->lauf, f->nummer, block, index, 0) : a->links;
    for (int64_t k = 0; k < a->argumente && k < 16; ++k)
    {
        ergebnis_ablegen(b, f, k, b->e->Argument(b->lauf, f->nummer, block, index, k));
    }
    int platz = f->platz && erster >= 0;
    if (platz)
    {
        nicht_null(b, a, erster);
        if (b->fasern) schreib(b, "platz = platz%lld(); ", (long long)f->nummer);
        schreib(b, "__builtin_memmove(platz, P(v%lld), %lld); ", (long long)erster, (long long)f->r.rückgabe_bytes);
    }
    if (f->arena)
    {
        // Was hinter der Marke steht, bleibt bis zur nächsten ALLOKA erhalten; länger braucht es niemand
        schreib(b, "sss_rt_marke_setzen(marke); ");
    }
    if (platz)
    {
        schreib(b, "return (Z)platz;");
        return;
    }
    if (f->r.rückgabe == SSS_TYP_EINHEIT)
    {
        schreib(b, "return;");
    }
    else if (erster >= 0)
    {
        schreib(b, "return (%s)v%lld;", typ(f->r.rückgabe), (long long)erster);
    }
    else
    {
        schreib(b, "return (%s){0};", typ(f->r.rückgabe));
    }
}

static void
ausgabe(bau_t* b, const SSS_befehl_t* a)
{
    long long l = (long long)a->links;
    const char* teil = a->zahl == SSS_AUSGABE_TEIL ? "teil_" : "";
    switch (a->zahl)
    {
        case SSS_AUSGABE_ANFANG: schreib(b, "sss_rt_ausgabe_anfang();"); return;
        case SSS_AUSGABE_ENDE: schreib(b, "sss_rt_ausgabe_ende();"); return;
        case SSS_AUSGABE_ROH_TEXT: schreib(b, "sss_rt_ausgabe_roh_text(P(v%lld));", l); return;
        case SSS_AUSGABE_ROH: schreib(b, "sss_rt_roh_ausgabe(P(v%lld));", l); return;
        case SSS_AUSGABE_DEZIMAL_BYTES: schreib(b, "sss_rt_dezimal_bytes(P(v%lld));", l); return;
        default: break;
    }
    if (a->typ == SSS_TYP_TEXT) schreib(b, "sss_rt_ausgabe_%stext(P(v%lld));", teil, l);
    else if (ist_128(a->typ)) schreib(b, "sss_rt_ausgabe_%s128(&v%lld, %d);", teil, l, a->typ == SSS_TYP_G128);
    else if (a->typ == SSS_TYP_BOOL) schreib(b, "sss_rt_ausgabe_%sbool(v%lld);", teil, l);
    else if (a->typ == SSS_TYP_D32) schreib(b, "sss_rt_ausgabe_%sd32(v%lld);", teil, l);
    else if (a->typ == SSS_TYP_D64) schreib(b, "sss_rt_ausgabe_%s(v%lld);", teil[0] != '\0' ? "teil_d64" : "dezimal", l);
    else if (a->typ >= SSS_TYP_N8 && a->typ <= SSS_TYP_N64) schreib(b, "sss_rt_ausgabe_%snat(v%lld);", teil, l);
    else schreib(b, "sss_rt_ausgabe_%sganz((G64)v%lld);", teil, l);
}

static void
rechnen(bau_t* b, const SSS_befehl_t* a)
{
    long long z = (long long)a->ziel, l = (long long)a->links, r = (long long)a->rechts;
    const char* t = typ(a->typ);
    int umbruch = a->art == SSS_BEFEHL_ADD_UMBRUCH || a->art == SSS_BEFEHL_SUB_UMBRUCH || a->art == SSS_BEFEHL_MUL_UMBRUCH;
    int add = a->art == SSS_BEFEHL_ADD || a->art == SSS_BEFEHL_ADD_UMBRUCH;
    int sub = a->art == SSS_BEFEHL_SUB || a->art == SSS_BEFEHL_SUB_UMBRUCH;
    const char* zeichen = add ? "+" : sub ? "-" : "*";
    const char* n = ist_128(a->typ) ? "N128" : "N64";
    if (ist_128(a->typ) && (a->art == SSS_BEFEHL_MUL || a->art == SSS_BEFEHL_DIV || a->art == SSS_BEFEHL_MOD))
    {
        // Unten steht die Rechnung, Bit 8 heißt mit Vorzeichen, Bit 9 prüfen; zurück kommt die Falle
        int rechnung = a->art == SSS_BEFEHL_MUL ? MAL_128 : a->art == SSS_BEFEHL_DIV ? DIV_128 : MOD_128;
        schreib(b, "switch (sss_rt_128_versuchen(%d, &v%lld, &v%lld, &v%lld)) { case 0: break;",
            rechnung | (a->typ == SSS_TYP_G128) << 8 | (a->art == SSS_BEFEHL_MUL && b->p.prüft_überlauf) << 9, z, l, r);
        for (int grund = 1; grund <= 3; ++grund)
        {
            schreib(b, " case %d: ", grund);
            falle(b, a, grund);
        }
        schreib(b, " }");
        return;
    }
    switch (a->art)
    {
        case SSS_BEFEHL_DIV:
        case SSS_BEFEHL_MOD:
        {
            int div = a->art == SSS_BEFEHL_DIV;
            schreib(b, "if (v%lld == 0) ", r);
            falle(b, a, div ? 2 : 3);
            // Kleinste Zahl : -1 wäre in C ein Fehler; hier bricht sie um, und der Rest ist 0
            if (ist_dezimal(a->typ)) schreib(b, " v%lld = v%lld / v%lld;", z, l, r);
            else if (a->typ > SSS_TYP_G64) schreib(b, " v%lld = (%s)(v%lld %s v%lld);", z, t, l, div ? "/" : "%", r);
            else if (div) schreib(b, " v%lld = (%s)(v%lld == -1 ? 0 - (N64)v%lld : (N64)(v%lld / v%lld));", z, t, r, l, l, r);
            else schreib(b, " v%lld = (%s)(v%lld == -1 ? 0 : v%lld %% v%lld);", z, t, r, l, r);
            return;
        }
        case SSS_BEFEHL_MATHE:
            schreib(b, "v%lld = (%s)sss_rt_mathe_%s(v%lld", z, t, mathe[a->zahl], l);
            if (r >= 0) schreib(b, ", v%lld", r);
            schreib(b, ");");
            return;
        default: break;
    }
    if (ist_dezimal(a->typ))
    {
        schreib(b, "v%lld = v%lld %s v%lld;", z, l, zeichen, r);
    }
    else if (!umbruch && b->p.prüft_überlauf && ist_ganz(a->typ))
    {
        schreib(b, "{ %s t; if (__builtin_%s_overflow((%s)v%lld, (%s)v%lld, &t)) ", t, add ? "add" : sub ? "sub" : "mul", t, l, t, r);
        falle(b, a, 1);
        schreib(b, " v%lld = t; }", z);
    }
    else
    {
        schreib(b, "v%lld = (%s)((%s)v%lld %s (%s)v%lld);", z, t, n, l, zeichen, n, r);
    }
}

static void
wandeln(bau_t* b, const routine_t* f, const SSS_befehl_t* a)
{
    long long z = (long long)a->ziel, l = (long long)a->links;
    uint32_t von = (uint32_t)a->zahl;
    if (a->typ == SSS_TYP_BOOL) schreib(b, "v%lld = v%lld != 0;", z, l);
    else if (ist_dezimal(a->typ) && ist_128(von))
    {
        schreib(b, "v%lld = (%s)sss_rt_128_nach_d64(&v%lld, %d);", z, typ(a->typ), l, von == SSS_TYP_G128);
    }
    else if (ist_128(a->typ) && ist_dezimal(b->e->WertTyp(b->lauf, f->nummer, a->links)))
    {
        schreib(b, "sss_rt_128_von_d64((G64)bits_D64(v%lld), &v%lld, %d);", l, z, a->typ == SSS_TYP_G128);
    }
    else if (ist_dezimal(von) || ist_dezimal(b->e->WertTyp(b->lauf, f->nummer, a->links)))
    {
        schreib(b, ist_dezimal(a->typ) ? "v%lld = (%s)v%lld;" : "v%lld = (%s)ganz(v%lld);", z, typ(a->typ), l);
    }
    else schreib(b, "v%lld = (%s)(%s)v%lld;", z, typ(a->typ), typ(von), l);
}

// --- Bündel ---
// Was Clang mit ganzen Vektoren genau so rechnet wie SSS, steht als eine Rechnung da, der Rest als Schleife über die Bahnen

// Schneidet `x` auf den Zahlenbereich einer schmalen Bahn ab
static void
gesättigt(bau_t* b, uint32_t t)
{
    int vorzeichen = t <= SSS_TYP_G64;
    int bits = 8 << (t - (vorzeichen ? SSS_TYP_G8 : SSS_TYP_N8));
    long long oben = (1LL << (bits - vorzeichen)) - 1;
    if (vorzeichen) schreib(b, "x < %lldLL ? %lldLL : ", -oben - 1, -oben - 1);
    else schreib(b, "x < 0 ? 0 : ");
    schreib(b, "x > %lldLL ? %lldLL : x", oben, oben);
}

static void
bündel_rechnen(bau_t* b, const SSS_befehl_t* a, uint32_t quelle)
{
    long long z = (long long)a->ziel, l = (long long)a->links, r = (long long)a->rechts;
    int n = bahnen(a->typ);
    const char* t = typ(bahn(a->typ));
    const char* von = typ(bahn(quelle));
    if (a->zahl == SSS_BÜNDEL_UMDEUTEN)
    {
        schreib(b, "v%lld = (%s)v%lld;", z, typ(a->typ), l);
        return;
    }
    if (a->zahl == SSS_BÜNDEL_TAFEL)
    {
        schreib(b, "{ N8X16 x = (N8X16)v%lld, y = (N8X16)v%lld, e; for (int i = 0; i < 16; ++i) e[i] = y[i] > 15 ? 0 : x[y[i] & 15]; "
            "v%lld = (%s)e; }", l, r, z, typ(a->typ));
        return;
    }
    schreib(b, "for (int i = 0; i < %d; ++i) ", n);
    switch (a->zahl)
    {
        // Mit NaN gilt keins von beiden, dann zählt rechts
        case SSS_BÜNDEL_MIN: schreib(b, "v%lld[i] = v%lld[i] < v%lld[i] ? v%lld[i] : v%lld[i];", z, l, r, l, r); break;
        case SSS_BÜNDEL_MAX: schreib(b, "v%lld[i] = v%lld[i] > v%lld[i] ? v%lld[i] : v%lld[i];", z, l, r, l, r); break;
        case SSS_BÜNDEL_ADDIERE_GESÄTTIGT:
        case SSS_BÜNDEL_SUBTRAHIERE_GESÄTTIGT:
            schreib(b, "{ G64 x = (G64)v%lld[i] %c (G64)v%lld[i]; v%lld[i] = (%s)(", l,
                a->zahl == SSS_BÜNDEL_ADDIERE_GESÄTTIGT ? '+' : '-', r, z, t);
            gesättigt(b, bahn(a->typ));
            schreib(b, "); }");
            break;
        case SSS_BÜNDEL_MITTEL: schreib(b, "v%lld[i] = (%s)(((G64)v%lld[i] + v%lld[i] + 1) >> 1);", z, t, l, r); break;
        case SSS_BÜNDEL_MAL_HOCH: schreib(b, "v%lld[i] = (%s)((G64)v%lld[i] * v%lld[i] >> 16);", z, t, l, r); break;
        case SSS_BÜNDEL_MAL_PAARE:
            schreib(b, "v%lld[i] = (%s)((G64)v%lld[2 * i] * v%lld[2 * i] + (G64)v%lld[2 * i + 1] * v%lld[2 * i + 1]);", z, t, l, r, l, r);
            break;
        case SSS_BÜNDEL_VERZAHNEN_UNTEN:
        case SSS_BÜNDEL_VERZAHNEN_OBEN:
        {
            int ab = a->zahl == SSS_BÜNDEL_VERZAHNEN_OBEN ? n / 2 : 0;
            schreib(b, "v%lld[i] = i %% 2 == 0 ? v%lld[i / 2 + %d] : v%lld[i / 2 + %d];", z, l, ab, r, ab);
        } break;
        case SSS_BÜNDEL_VERENGEN:
            // N64 bleibt ohne Vorzeichen, sonst wäre das Größte negativ
            schreib(b, "{ %s x = i < %d ? v%lld[i] : v%lld[i - %d]; v%lld[i] = (%s)(",
                ist_dezimal(bahn(quelle)) ? von : bahn(quelle) == SSS_TYP_N64 ? "N64" : "G64", n / 2, l, r, n / 2, z, t);
            if (ist_dezimal(bahn(quelle))) schreib(b, "x");
            else gesättigt(b, bahn(a->typ));
            schreib(b, "); }");
            break;
        case SSS_BÜNDEL_BETRAG: schreib(b, "v%lld[i] = (%s)(v%lld[i] < 0 ? 0 - (N64)v%lld[i] : (N64)v%lld[i]);", z, t, l, l, l); break;
        case SSS_BÜNDEL_ERWEITERN_UNTEN: schreib(b, "v%lld[i] = v%lld[i];", z, l); break;
        case SSS_BÜNDEL_ERWEITERN_OBEN: schreib(b, "v%lld[i] = v%lld[i + %d];", z, l, n); break;
        default: break;
    }
}

// Alles, was mit Bündeln anders geht als mit einzelnen Werten; 0: Das gibt es auch so
static int
bündel(bau_t* b, const routine_t* f, const SSS_befehl_t* a, long long arg)
{
    long long z = (long long)a->ziel, l = (long long)a->links, r = (long long)a->rechts;
    uint32_t quelle = a->links >= 0 ? b->e->WertTyp(b->lauf, f->nummer, a->links) : 0;
    if (!ist_bündel(a->typ) && !ist_bündel(quelle))
    {
        return 0;
    }
    const char* g = typ(a->typ); // das ganze Bündel
    const char* t = ist_bündel(a->typ) ? typ(bahn(a->typ)) : g;
    int n = ist_bündel(a->typ) ? bahnen(a->typ) : 0;
    int komma = ist_bündel(a->typ) && ist_dezimal(bahn(a->typ));
    switch (a->art)
    {
        case SSS_BEFEHL_KONST_NICHTS: schreib(b, "v%lld = (%s){0};", z, g); return 1;
        case SSS_BEFEHL_KONST_BÜNDEL:
            schreib(b, "v%lld = (%s)(N64X2){ 0x%llxULL, 0x%llxULL };", z, g, (unsigned long long)a->zahl, (unsigned long long)a->hoch);
            return 1;
        case SSS_BEFEHL_ERGEBNIS:
            schreib(b, "v%lld = (%s)(N64X2){ erg[%lld], erg[%lld] };", z, g, (long long)a->zahl, (long long)a->zahl + 16);
            return 1;

        case SSS_BEFEHL_ADD:
        case SSS_BEFEHL_SUB:
        case SSS_BEFEHL_MUL:
            if (!komma && b->p.prüft_überlauf)
            {
                schreib(b, "{ int zu_groß = 0; for (int i = 0; i < %d; ++i) { %s t; zu_groß |= __builtin_%s_overflow(v%lld[i], v%lld[i], &t); "
                    "v%lld[i] = t; } if (zu_groß) ", n, t, a->art == SSS_BEFEHL_ADD ? "add" : a->art == SSS_BEFEHL_SUB ? "sub" : "mul", l, r, z);
                falle(b, a, 1);
                schreib(b, " }");
                return 1;
            }
            schreib(b, "v%lld = v%lld %c v%lld;", z, l, a->art == SSS_BEFEHL_ADD ? '+' : a->art == SSS_BEFEHL_SUB ? '-' : '*', r);
            return 1;
        case SSS_BEFEHL_ADD_UMBRUCH: schreib(b, "v%lld = v%lld + v%lld;", z, l, r); return 1;
        case SSS_BEFEHL_SUB_UMBRUCH: schreib(b, "v%lld = v%lld - v%lld;", z, l, r); return 1;
        case SSS_BEFEHL_MUL_UMBRUCH: schreib(b, "v%lld = v%lld * v%lld;", z, l, r); return 1;
        case SSS_BEFEHL_DIV: // nur Kommazahlen
            schreib(b, "for (int i = 0; i < %d; ++i) if (v%lld[i] == 0) ", n, r);
            falle(b, a, 2);
            schreib(b, " v%lld = v%lld / v%lld;", z, l, r);
            return 1;
        case SSS_BEFEHL_NEG: schreib(b, "v%lld = -v%lld;", z, l); return 1;
        case SSS_BEFEHL_MATHE:
            // Die Wurzel ist ein Maschinenbefehl; fürs Runden riefe Clang eine C-Bibliothek, die es hier nicht gibt
            schreib(b, "for (int i = 0; i < %d; ++i) v%lld[i] = (%s)%s%s(v%lld[i]);", n, z, t,
                a->zahl == SSS_MATHE_WURZEL || a->zahl == SSS_MATHE_ABS ? "" : "sss_rt_mathe_",
                a->zahl == SSS_MATHE_WURZEL ? "__builtin_sqrt" : a->zahl == SSS_MATHE_ABS ? "__builtin_fabs" : mathe[a->zahl], l);
            return 1;
        case SSS_BEFEHL_WANDELN:
            schreib(b, ist_dezimal(bahn(quelle)) && !komma ? "for (int i = 0; i < %d; ++i) v%lld[i] = (%s)ganz(v%lld[i]);"
                : "for (int i = 0; i < %d; ++i) v%lld[i] = (%s)v%lld[i];", n, z, t, l);
            return 1;

        case SSS_BEFEHL_BIT_NICHT: schreib(b, "v%lld = (%s)~(N64X2)v%lld;", z, g, l); return 1;
        case SSS_BEFEHL_BIT_UND: schreib(b, "v%lld = (%s)((N64X2)v%lld & (N64X2)v%lld);", z, g, l, r); return 1;
        case SSS_BEFEHL_BIT_ODER: schreib(b, "v%lld = (%s)((N64X2)v%lld | (N64X2)v%lld);", z, g, l, r); return 1;
        case SSS_BEFEHL_BIT_XOR: schreib(b, "v%lld = (%s)((N64X2)v%lld ^ (N64X2)v%lld);", z, g, l, r); return 1;
        // Die Weite zählt modulo 64, auch wenn die Bahn schmaler ist
        case SSS_BEFEHL_SCHIEBEN_LINKS:
            schreib(b, "for (int i = 0; i < %d; ++i) v%lld[i] = (%s)((N64)v%lld[i] << (v%lld & 63));", n, z, t, l, r);
            return 1;
        case SSS_BEFEHL_SCHIEBEN_RECHTS:
            schreib(b, "for (int i = 0; i < %d; ++i) v%lld[i] = (%s)((%s)v%lld[i] >> (v%lld & 63));", n, z, t, breit(bahn(a->typ)), l, r);
            return 1;

        case SSS_BEFEHL_GLEICH:
        case SSS_BEFEHL_UNGLEICH:
        case SSS_BEFEHL_KLEINER:
        case SSS_BEFEHL_KLEINER_GLEICH:
        case SSS_BEFEHL_GRÖSSER:
        case SSS_BEFEHL_GRÖSSER_GLEICH:
        {
            static const char* const zeichen[] = { "==", "!=", "<", "<=", ">", ">=" };
            schreib(b, "v%lld = (%s)(v%lld %s v%lld);", z, typ(b->e->WertTyp(b->lauf, f->nummer, a->ziel)), l,
                zeichen[a->art - SSS_BEFEHL_GLEICH], r);
        } return 1;

        case SSS_BEFEHL_BÜNDEL_ALLE: schreib(b, "for (int i = 0; i < %d; ++i) v%lld[i] = (%s)v%lld;", n, z, t, l); return 1;
        case SSS_BEFEHL_BÜNDEL_BAHN_LESEN: schreib(b, "v%lld = (%s)v%lld[%lld];", z, t, l, (long long)a->zahl); return 1;
        case SSS_BEFEHL_BÜNDEL_BAHN_SETZEN:
            schreib(b, "v%lld = v%lld; v%lld[%lld] = (%s)v%lld;", z, l, z, (long long)a->zahl, t, r);
            return 1;
        case SSS_BEFEHL_BÜNDEL_WÄHLEN:
            schreib(b, "v%lld = (%s)(((N64X2)v%lld & (N64X2)v%lld) | (~(N64X2)v%lld & (N64X2)v%lld));", z, g, l, r, l, arg);
            return 1;
        case SSS_BEFEHL_BÜNDEL_BITS:
        {
            int m = bahnen(quelle);
            // Es zählt das oberste Bit jeder Bahn
            schreib(b, "{ N32 m = 0; for (int i = 0; i < %d; ++i) m |= (N32)(((N8X16)v%lld)[i * %d + %d] >> 7) << i; v%lld = (%s)",
                m, l, 16 / m, 16 / m - 1, z, t);
            schreib(b, a->zahl == 0 ? "m; }" : a->zahl == 1 ? "__builtin_popcount(m); }" : "(m != 0 ? __builtin_ctz(m) : %d); }", m);
        } return 1;
        case SSS_BEFEHL_BÜNDEL_ORDNEN:
            schreib(b, "v%lld = (%s)__builtin_shufflevector((N8X16)v%lld, (N8X16){0}", z, g, l);
            for (int i = 0; i < 16; ++i)
            {
                unsigned stelle = (unsigned)((uint64_t)(i < 8 ? a->zahl : a->hoch) >> (i % 8 * 8)) & 255U;
                schreib(b, ", %u", stelle > 15 ? 16U : stelle);
            }
            schreib(b, ");");
            return 1;
        case SSS_BEFEHL_BÜNDEL_RECHNEN: bündel_rechnen(b, a, quelle); return 1;
        default: return 0;
    }
}

static void
befehl(bau_t* b, const routine_t* f, int64_t block, int64_t index)
{
    SSS_befehl_t a;
    b->e->Befehl(b->lauf, f->nummer, block, index, &a);
    long long z = (long long)a.ziel, l = (long long)a.links, r = (long long)a.rechts, zahl = (long long)a.zahl;
    long long arg = (long long)b->e->Argument(b->lauf, f->nummer, block, index, 0);
    const char* t = typ(a.typ);
    const char* q = a.links >= 0 ? breit(b->e->WertTyp(b->lauf, f->nummer, a.links)) : "N64";
    const char* n = ist_128(a.typ) ? "N128" : "N64";
    int weite = ist_128(a.typ) ? 127 : 63;
    int komma = a.links >= 0 && ist_dezimal(b->e->WertTyp(b->lauf, f->nummer, a.links));
    schreib(b, "    ");
    if (bündel(b, f, &a, arg))
    {
        schreib(b, "\n");
        return;
    }
    switch (a.art)
    {
        case SSS_BEFEHL_KONST_GANZ:
            schreib(b, "v%lld = (%s)0x%llxULL;", z, t, (unsigned long long)a.zahl);
            if (ist_128(a.typ)) schreib(b, " v%lld |= (%s)0x%llxULL << 64;", z, t, (unsigned long long)a.hoch);
            break;
        case SSS_BEFEHL_KONST_BOOL: schreib(b, "v%lld = %d;", z, a.zahl != 0); break;
        case SSS_BEFEHL_KONST_NICHTS: schreib(b, "v%lld = 0;", z); break;
        case SSS_BEFEHL_KONST_DEZIMAL:
        {
            unsigned long long bits = 0;
            memcpy(&bits, &a.dezimal, 8);
            schreib(b, "v%lld = (%s)aus_D64(0x%llxULL);", z, t, bits);
        } break;
        case SSS_BEFEHL_KONST_TEXT: schreib(b, "v%lld = (Z)&texte[%lld];", z, zahl); break;
        case SSS_BEFEHL_PARAMETER: schreib(b, "v%lld = p%lld;", z, zahl); break;
        case SSS_BEFEHL_KOPIE: schreib(b, "v%lld = v%lld;", z, l); break;
        case SSS_BEFEHL_WANDELN: wandeln(b, f, &a); break;

        case SSS_BEFEHL_ADD:
        case SSS_BEFEHL_SUB:
        case SSS_BEFEHL_MUL:
        case SSS_BEFEHL_DIV:
        case SSS_BEFEHL_MOD:
        case SSS_BEFEHL_ADD_UMBRUCH:
        case SSS_BEFEHL_SUB_UMBRUCH:
        case SSS_BEFEHL_MUL_UMBRUCH:
        case SSS_BEFEHL_MATHE: rechnen(b, &a); break;
        case SSS_BEFEHL_NEG: schreib(b, komma ? "v%lld = -v%lld;" : "v%lld = 0 - v%lld;", z, l); break;
        case SSS_BEFEHL_NICHT: schreib(b, "v%lld = v%lld == 0;", z, l); break;
        case SSS_BEFEHL_BIT_NICHT: schreib(b, "v%lld = (%s)~v%lld;", z, t, l); break;
        case SSS_BEFEHL_BIT_UND: schreib(b, "v%lld = (%s)(v%lld & v%lld);", z, t, l, r); break;
        case SSS_BEFEHL_BIT_ODER: schreib(b, "v%lld = (%s)(v%lld | v%lld);", z, t, l, r); break;
        case SSS_BEFEHL_BIT_XOR: schreib(b, "v%lld = (%s)(v%lld ^ v%lld);", z, t, l, r); break;
        case SSS_BEFEHL_SCHIEBEN_LINKS: schreib(b, "v%lld = (%s)((%s)v%lld << (v%lld & %d));", z, t, n, l, r, weite); break;
        case SSS_BEFEHL_SCHIEBEN_RECHTS: schreib(b, "v%lld = (%s)((%s)v%lld >> (v%lld & %d));", z, t, breit(a.typ), l, r, weite); break;

        case SSS_BEFEHL_GLEICH:
        case SSS_BEFEHL_UNGLEICH:
        case SSS_BEFEHL_KLEINER:
        case SSS_BEFEHL_KLEINER_GLEICH:
        case SSS_BEFEHL_GRÖSSER:
        case SSS_BEFEHL_GRÖSSER_GLEICH:
        {
            static const char* const zeichen[] = { "==", "!=", "<", "<=", ">", ">=" };
            const char* v = zeichen[a.art - SSS_BEFEHL_GLEICH];
            if (komma) schreib(b, "v%lld = v%lld %s v%lld;", z, l, v, r);
            else schreib(b, "v%lld = (%s)v%lld %s (%s)v%lld;", z, q, l, v, q, r);
        } break;
        case SSS_BEFEHL_TEXT_VERGLEICHEN: schreib(b, "v%lld = (%s)sss_rt_text_vergleich(P(v%lld), P(v%lld));", z, t, l, r); break;

        case SSS_BEFEHL_ALLOKA:
        {
            long long bytes = a.zahl > 0 ? zahl : 8;
            if (in_arena(f, &a)) schreib(b, "v%lld = (Z)sss_rt_alloka(%lld);", z, bytes);
            else schreib(b, "__builtin_memset(a%lld, 0, %lld); v%lld = (Z)a%lld;", z, bytes, z, z);
        } break;
        case SSS_BEFEHL_GLOBAL_ADRESSE: schreib(b, "v%lld = (Z)g%lld;", z, zahl); break;
        case SSS_BEFEHL_VTABLE_ADRESSE: schreib(b, "v%lld = (Z)w%lld;", z, zahl); break;
        case SSS_BEFEHL_ROUTINE_ADRESSE:
        {
            SSS_routine_t ziel = {0};
            b->e->Routine(b->lauf, a.zahl, &ziel);
            schreib(b, "v%lld = (Z)%c%lld;", z,
                ziel.merkmale & SSS_ROUTINE_FREMD && b->p.ziel != SSS_ZIEL_WEB ? 'x' : 'f', zahl);
        } break;
        case SSS_BEFEHL_RÜCKRUF_ADRESSE: schreib(b, "v%lld = (Z)c%lld;", z, zahl); break;
        case SSS_BEFEHL_ADRESSE_VERSATZ: schreib(b, "v%lld = v%lld + (Z)%lldLL;", z, l, zahl); break;
        case SSS_BEFEHL_ADRESSE_INDEX: schreib(b, "v%lld = v%lld + (Z)v%lld * (Z)%lldLL;", z, l, r, zahl); break;
        case SSS_BEFEHL_LADEN:
            nicht_null(b, &a, a.links);
            schreib(b, "v%lld = AN(%s, v%lld)%s;", z, t, l, a.typ == SSS_TYP_BOOL ? " != 0" : "");
            break;
        case SSS_BEFEHL_SPEICHERN:
            nicht_null(b, &a, a.links);
            schreib(b, "AN(%s, v%lld) = (%s)v%lld;", t, l, t, r);
            break;
        case SSS_BEFEHL_KOPIEREN:
            if (a.zahl > 0)
            {
                nicht_null(b, &a, a.links);
                nicht_null(b, &a, a.rechts);
                schreib(b, "__builtin_memmove(P(v%lld), P(v%lld), %lld);", l, r, zahl);
            }
            break;
        case SSS_BEFEHL_NULLEN:
            if (a.zahl > 0)
            {
                nicht_null(b, &a, a.links);
                schreib(b, "__builtin_memset(P(v%lld), 0, %lld);", l, zahl);
            }
            break;
        case SSS_BEFEHL_SPEICHER_KOPIEREN: schreib(b, "sss_rt_kopieren(P(v%lld), P(v%lld), v%lld);", l, r, arg); break;
        case SSS_BEFEHL_SPEICHER_SETZEN: schreib(b, "sss_rt_speicher_setzen(P(v%lld), v%lld, v%lld);", l, r, arg); break;
        case SSS_BEFEHL_SPEICHER_VERGLEICHEN:
            schreib(b, "v%lld = (%s)sss_rt_speicher_vergleichen(P(v%lld), P(v%lld), v%lld);", z, t, l, r, arg);
            break;

        case SSS_BEFEHL_ATOMAR_LADEN: schreib(b, "v%lld = __atomic_load_n((%s*)v%lld, __ATOMIC_SEQ_CST);", z, t, l); break;
        case SSS_BEFEHL_ATOMAR_SPEICHERN: schreib(b, "__atomic_store_n((%s*)v%lld, (%s)v%lld, __ATOMIC_SEQ_CST);", t, l, t, r); break;
        case SSS_BEFEHL_ATOMAR_ADDIEREN:
            schreib(b, "v%lld = __atomic_fetch_add((%s*)v%lld, (%s)v%lld, __ATOMIC_SEQ_CST);", z, t, l, t, r);
            break;
        case SSS_BEFEHL_ATOMAR_TAUSCHEN:
            schreib(b, "v%lld = __atomic_exchange_n((%s*)v%lld, (%s)v%lld, __ATOMIC_SEQ_CST);", z, t, l, t, r);
            break;
        case SSS_BEFEHL_ATOMAR_TAUSCHEN_WENN:
            schreib(b, "{ %s t = (%s)v%lld; __atomic_compare_exchange_n((%s*)v%lld, &t, (%s)v%lld, 0, __ATOMIC_SEQ_CST, "
                "__ATOMIC_SEQ_CST); v%lld = t; }", t, t, r, t, l, t, arg, z);
            break;

        case SSS_BEFEHL_FADEN_STARTEN:
            schreib(b, "v%lld = sss_rt_faden_starten(P(v%lld), P(v%lld), v%lld, P(u));", z, l, r, arg);
            break;
        case SSS_BEFEHL_FADEN_WARTEN: schreib(b, "sss_rt_faden_warten(v%lld);", l); break;
        case SSS_BEFEHL_FADEN_LOSLÖSEN: schreib(b, "sss_rt_faden_loslösen(v%lld);", l); break;
        case SSS_BEFEHL_FASER_STARTEN:
            schreib(b, "v%lld = sss_rt_faser_starten(P(v%lld), P(v%lld), v%lld, P(u));", z, l, r, arg);
            break;
        case SSS_BEFEHL_FASER_NACHGEBEN: schreib(b, "sss_rt_faser_nachgeben();"); break;
        case SSS_BEFEHL_ADRESSE_WARTEN: schreib(b, "v%lld = sss_rt_adresse_warten(P(v%lld), v%lld, v%lld);", z, l, r, arg); break;
        case SSS_BEFEHL_ADRESSE_WECKEN: schreib(b, "sss_rt_adresse_wecken(P(v%lld), v%lld);", l, r); break;
        case SSS_BEFEHL_FASER_DIENST: schreib(b, "v%lld = sss_rt_faser_dienst(v%lld, v%lld);", z, l, r); break;

        case SSS_BEFEHL_AUFRUF:
        case SSS_BEFEHL_AUFRUF_INDIREKT: aufruf(b, f, block, index, &a); break;
        case SSS_BEFEHL_ERGEBNIS:
            schreib(b, ist_dezimal(a.typ) ? "v%lld = aus_%s(erg[%lld]);" : "v%lld = (%s)erg[%lld];", z, t, zahl);
            if (ist_128(a.typ)) schreib(b, " v%lld |= (%s)erg[%lld] << 64;", z, t, zahl + 16);
            break;

        case SSS_BEFEHL_UMGEBUNG_LADEN: schreib(b, "v%lld = u;", z); break;
        case SSS_BEFEHL_UMGEBUNG_SETZEN: schreib(b, "u = v%lld;", l); break;
        case SSS_BEFEHL_UMGEBUNG_MERKEN: schreib(b, "sss_rt_umgebung_merken(P(v%lld));", l); break;

        case SSS_BEFEHL_AUSGABE: ausgabe(b, &a); break;
        case SSS_BEFEHL_PROTOKOLL_ZEILE: schreib(b, "sss_rt_protokoll_zeile(P(v%lld), P(v%lld));", l, r); break;
        case SSS_BEFEHL_LECK_MELDEN: schreib(b, "sss_rt_leck_melden(v%lld, v%lld);", l, r); break;
        case SSS_BEFEHL_PROGRAMM_ARGUMENTE:
            if (b->p.ziel == SSS_ZIEL_WEB) schreib(b, "v%lld = (%s)sss_rt_web_argumente(P(v%lld), v%lld);", z, t, l, r);
            else schreib(b, "v%lld = 0;", z);
            break;
        case SSS_BEFEHL_STAPELVERLAUF: // Aus C heraus sind die Rahmen der Routinen nicht zu finden
            schreib(b, "v%lld = 0;", z);
            break;
        case SSS_BEFEHL_PROZESSOR_KANN: schreib(b, "v%lld = sss_rt_prozessor_kann(%lld);", z, zahl); break;

        case SSS_BEFEHL_SPRUNG: springen(b, f, block, index, a.dann_block, 0); break;
        case SSS_BEFEHL_VERZWEIGUNG:
            schreib(b, "if (v%lld) ", l);
            springen(b, f, block, index, a.dann_block, 0);
            schreib(b, " else ");
            springen(b, f, block, index, a.sonst_block, a.argumente);
            break;
        case SSS_BEFEHL_RÜCKGABE: rückgabe(b, f, block, index, &a); break;
        case SSS_BEFEHL_PANIK:
            if (a.hoch != 0) schreib(b, "sss_rt_panik_ende();");
            else if (a.links >= 0) schreib(b, "sss_rt_panik_text(P(v%lld));", l);
            else schreib(b, "sss_rt_panik(%lld);", zahl);
            break;
        default: // kommt nicht vor: `können` nennt nur, was oben steht
            b->e->MeldenBefehl(b->lauf, SSS_SCHWERE_FEHLER, f->nummer, block, index, TEXT_AUS("Unbekannter Befehl."));
            break;
    }
    schreib(b, "\n");
}

static void
routine(bau_t* b, int64_t nummer, const SSS_routine_t* r)
{
    routine_t f = { .nummer = nummer, .r = *r };
    int liefert_adresse = r->rückgabe == SSS_TYP_ZEIGER || r->rückgabe == SSS_TYP_TEXT;
    for (int64_t i = 0; i < r->rückgaben; ++i)
    {
        uint32_t t = b->e->RückgabeTyp(b->lauf, nummer, i);
        liefert_adresse = liefert_adresse || t == SSS_TYP_ZEIGER || t == SSS_TYP_TEXT;
    }
    // Eine Adresse unbekannter Größe zeigt vielleicht auf einen eigenen Verbund
    f.platz = r->rückgabe_bytes > 0 && r->rückgabe_bytes <= ARENA_AB && r->rückgaben <= 1;
    if (liefert_adresse && !f.platz) gelieferte_suchen(b, &f);

    if (f.platz && b->fasern)
    {
        schreib(b, "FRISCH char* platz%lld(void)\n{\n    static _Thread_local _Alignas(16) char platz[%lld];\n"
            "    char* p = platz;\n    __asm__ volatile(\"\" : \"+r\"(p) : : \"memory\");\n    return p;\n}\n",
            (long long)nummer, (long long)r->rückgabe_bytes);
    }
    schreib(b, "LOKAL ");
    kopf(b, nummer, r, 'f');
    schreib(b, "\n{\n");
    for (int64_t w = 0; w < r->werte; ++w)
    {
        uint32_t t = b->e->WertTyp(b->lauf, nummer, w);
        if (t != SSS_TYP_EINHEIT && t != 0)
        {
            schreib(b, "    %s v%lld;\n", typ(t), (long long)w);
        }
    }
    int ruft = 0;
    for (int64_t i = 0; i < r->blöcke; ++i)
    {
        for (int64_t k = 0; k < b->e->Befehlszahl(b->lauf, nummer, i); ++k)
        {
            SSS_befehl_t a;
            b->e->Befehl(b->lauf, nummer, i, k, &a);
            f.ergebnis = f.ergebnis || (a.art == SSS_BEFEHL_ERGEBNIS && a.zahl == 0);
            ruft = ruft || a.art == SSS_BEFEHL_AUFRUF || a.art == SSS_BEFEHL_AUFRUF_INDIREKT;
            if (a.art == SSS_BEFEHL_ALLOKA)
            {
                if (in_arena(&f, &a)) f.arena = 1;
                else schreib(b, "    _Alignas(16) char a%lld[%lld];\n", (long long)a.ziel, a.zahl > 0 ? (long long)a.zahl : 8);
            }
        }
    }
    if (f.arena) schreib(b, "    G64 marke = sss_rt_marke_laden();\n");
    if (f.platz && b->fasern) schreib(b, "    char* platz;\n");
    else if (f.platz) schreib(b, "    static _Thread_local _Alignas(16) char platz[%lld];\n", (long long)r->rückgabe_bytes);
    if (ruft && b->fasern) schreib(b, "    UNTERBRECHEN\n"); // eine Rekursion rechnet auch ohne Schleife lange
    for (int64_t i = 0; i < r->blöcke; ++i)
    {
        schreib(b, "b%lld:;\n", (long long)i);
        for (int64_t k = 0; k < b->e->Befehlszahl(b->lauf, nummer, i); ++k)
        {
            befehl(b, &f, i, k);
        }
    }
    schreib(b, "}\n");
    free(f.geliefert);
}

// Ein Einstieg für C: `c7` für Rückrufe, `x7` mit dem Namen eines Exports
static void
einstieg(bau_t* b, int64_t nummer, const SSS_routine_t* r, char art)
{
    schreib(b, "%s", art == 'c' ? "LOKAL " : "__attribute__((visibility(\"default\"))) ");
    kopf(b, nummer, r, art);
    schreib(b, " { Z u = (Z)%s; ", art == 'c' ? "sss_rt_callback_betreten()" : "sss_rt_export_betreten(&modul)");
    int nische = (r->merkmale & SSS_ROUTINE_RÜCKGABE_NISCHE) != 0;
    int fasern = b->fasern && b->p.ziel != SSS_ZIEL_WEB;
    if (fasern && r->rückgabe != SSS_TYP_EINHEIT) schreib(b, "__auto_type e = %sf%lld(", nische ? "AN(Z, " : "", (long long)nummer);
    else schreib(b, "%sf%lld(", r->rückgabe == SSS_TYP_EINHEIT ? "" : nische ? "return AN(Z, " : "return ", (long long)nummer);
    for (int64_t i = 0; i < r->parameter; ++i)
    {
        int adresse = (b->e->ParameterMerkmale(b->lauf, nummer, i) & SSS_PARAMETER_NISCHE) != 0;
        schreib(b, "%sp%lld, ", adresse ? "(Z)&" : "", (long long)i);
    }
    schreib(b, "u)%s;", nische ? ")" : "");
    if (fasern) schreib(b, " sss_rt_callback_verlassen();%s", r->rückgabe != SSS_TYP_EINHEIT ? " return e;" : "");
    schreib(b, " }\n");
}

// --- Programm ---

// Alle Daten stehen in Teil 0, die anderen kennen nur, was `befehl` davon nennt
static void
feste_daten(bau_t* b)
{
    schreib(b, "#if TEIL != 0\nextern const Text texte[];\n");
    for (int64_t i = 0; i < b->p.globale; ++i)
    {
        schreib(b, "extern char g%lld[];\n", (long long)i);
    }
    for (int64_t i = 0; i < b->p.vtables; ++i)
    {
        schreib(b, "extern const char w%lld[];\n", (long long)i);
    }
    schreib(b, "#else\n");
    for (int64_t i = 0; i < b->p.texte; ++i)
    {
        SSS_text_t t = b->e->Festtext(b->lauf, i);
        schreib(b, "static const _Alignas(8) char t%lld[] = \"", (long long)i);
        for (int64_t k = 0; k < t.größe; ++k)
        {
            unsigned char z = (unsigned char)t.daten[k];
            if (z >= ' ' && z < 127 && z != '"' && z != '\\' && z != '?') schreib(b, "%c", z);
            else schreib(b, "\\%03o", z);
        }
        schreib(b, "\";\n");
    }
    schreib(b, "LOKAL const Text texte[] = {");
    for (int64_t i = 0; i < b->p.texte; ++i)
    {
        schreib(b, " { t%lld, %lld },", (long long)i, (long long)b->e->Festtext(b->lauf, i).größe);
    }
    schreib(b, " { 0, 0 } };\nstatic const char* const texte_daten[] = {");
    for (int64_t i = 0; i < b->p.texte; ++i)
    {
        schreib(b, " t%lld,", (long long)i);
    }
    schreib(b, " 0 };\nstatic const G64 texte_bytes[] = {");
    for (int64_t i = 0; i < b->p.texte; ++i)
    {
        schreib(b, " %lld,", (long long)b->e->Festtext(b->lauf, i).größe);
    }
    schreib(b, " 0 };\n");
    for (int64_t i = 0; i < b->p.globale; ++i)
    {
        SSS_global_t g;
        b->e->Global(b->lauf, i, &g);
        schreib(b, "LOKAL _Alignas(%lld) char g%lld[%lld];\n", (long long)g.ausrichtung, (long long)i, (long long)g.bytes);
    }
    // Mit 32 Bit breiten Zeigern ist `(Z)f1` keine Konstante; dort steht die obere Hälfte für sich
    int web = b->p.ziel == SSS_ZIEL_WEB;
    schreib(b, web ? "typedef struct { void* f; N32 oben; } Tafelplatz;\n" : "typedef Z Tafelplatz;\n");
    for (int64_t i = 0; i < b->p.vtables; ++i) // eine Tafel kann auf eine spätere zeigen
    {
        schreib(b, "LOKAL const _Alignas(8) Tafelplatz w%lld[%lld];\n", (long long)i, (long long)b->e->Vtablelänge(b->lauf, i) + 1);
    }
    for (int64_t i = 0; i < b->p.vtables; ++i)
    {
        int64_t länge = b->e->Vtablelänge(b->lauf, i);
        schreib(b, "LOKAL const _Alignas(8) Tafelplatz w%lld[%lld] = {", (long long)i, (long long)länge + 1);
        for (int64_t k = 0; k < länge; ++k)
        {
            int64_t ziel = b->e->Vtableroutine(b->lauf, i, k);
            int64_t tafel = b->e->Vtabletafel(b->lauf, i, k);
            if (ziel >= 0) schreib(b, web ? " { f%lld }," : " (Z)f%lld,", (long long)ziel);
            else if (tafel >= 0) schreib(b, web ? " { (void*)w%lld }," : " (Z)w%lld,", (long long)tafel);
            else schreib(b, web ? " { 0 }," : " 0,");
        }
        schreib(b, web ? " { 0 } };\n" : " 0 };\n");
    }
    schreib(b, "#endif\n");
}

static int
startet_fasern(bau_t* b)
{
    SSS_routine_t r;
    for (int64_t i = 0; i < b->p.routinen; ++i)
    {
        if (!b->e->Routine(b->lauf, i, &r)) continue;
        for (int64_t block = 0; block < r.blöcke; ++block)
        {
            for (int64_t k = 0; k < b->e->Befehlszahl(b->lauf, i, block); ++k)
            {
                SSS_befehl_t a;
                b->e->Befehl(b->lauf, i, block, k, &a);
                if (a.art == SSS_BEFEHL_FASER_STARTEN) return 1;
            }
        }
    }
    return 0;
}

static void
programm(bau_t* b)
{
    b->fasern = startet_fasern(b);
    schreib(b, "#ifndef TEILE\n#define TEILE 1\n#define TEIL 0\n#endif\n"
        "#if TEILE == 1\n#define LOKAL static\n#else\n#define LOKAL __attribute__((visibility(\"hidden\")))\n#endif\n%s", vorspann);
    if (b->fasern)
    {
        // Nach jedem Aufruf kann die Faser auf einem anderen Faden laufen. Clang merkte sich die Adresse einer fadenlokalen
        // Variable trotzdem, also holt sie jedes Mal eine Funktion, die es weder einbettet noch zusammenfasst
        schreib(b, "#define UNTERBRECHEN if (__builtin_expect(__atomic_load_n(&sss_rt_faser_bitte, __ATOMIC_RELAXED), 0)) "
            "sss_rt_faser_unterbrechen();\n"
            "#define FRISCH __attribute__((noinline)) static\n"
            "FRISCH Z* erg_hier(void)\n{\n    Z* p = erg;\n    __asm__ volatile(\"\" : \"+r\"(p) : : \"memory\");\n    return p;\n}\n"
            "#define erg erg_hier()\n");
    }
    for (size_t i = 0; i < sizeof(mathe) / sizeof(mathe[0]); ++i)
    {
        schreib(b, "D64 sss_rt_mathe_%s(D64%s);\n", mathe[i], i >= SSS_MATHE_ATAN2 ? ", D64" : "");
    }
    SSS_routine_t r;
    for (int64_t i = 0; i < b->p.routinen; ++i)
    {
        if (!b->e->Routine(b->lauf, i, &r) || r.merkmale & SSS_ROUTINE_ZEIGER)
        {
            continue;
        }
        if (r.merkmale & SSS_ROUTINE_FREMD && b->p.ziel == SSS_ZIEL_WEB)
        {
            web_hülle(b, i, &r);
            continue;
        }
        if (r.merkmale & (SSS_ROUTINE_FREMD | SSS_ROUTINE_EXPORT))
        {
            // Unter eigenem Namen, damit sich zwei Deklarationen derselben Funktion nicht streiten
            kopf(b, i, &r, 'x');
            schreib(b, " __asm__(\"%.*s\");\n", (int)r.symbol.größe, r.symbol.daten);
        }
        if ((r.merkmale & SSS_ROUTINE_FREMD) == 0)
        {
            schreib(b, "LOKAL ");
            kopf(b, i, &r, 'f');
            schreib(b, ";\nLOKAL ");
            kopf(b, i, &r, 'c');
            schreib(b, ";\n");
        }
    }
    feste_daten(b);
    schreib(b, "#if TEIL == 0\n");
    if (b->p.vorbereitung >= 0)
    {
        schreib(b, "static void vorbereiten(void* u) { f%lld((Z)u); }\n", (long long)b->p.vorbereitung);
    }
    schreib(b, "static const Modul modul = { %lld, texte_daten, texte_bytes, %lld, %s };\n", (long long)b->p.umgebung_bytes,
        (long long)b->p.texte, b->p.vorbereitung >= 0 ? "vorbereiten" : "0");
    schreib(b, "#endif\n");
    for (int64_t i = 0; i < b->p.routinen; ++i)
    {
        if (b->e->Routine(b->lauf, i, &r) && (r.merkmale & SSS_ROUTINE_FREMD) == 0)
        {
            schreib(b, "#if %lld %% TEILE == TEIL\n", (long long)i);
            routine(b, i, &r);
            einstieg(b, i, &r, 'c');
            if (r.merkmale & SSS_ROUTINE_EXPORT) einstieg(b, i, &r, 'x');
            schreib(b, "#endif\n");
        }
    }

    // Diese beiden ruft die Laufzeit
    schreib(b, "#if TEIL == 0\n");
    schreib(b, "void sss_faden_schale(void* f, void* daten, void* u) { ((void(*)(Z, Z))f)((Z)daten, (Z)u); }\n");
    if (b->p.start >= 0 && b->e->Routine(b->lauf, b->p.start, &r))
    {
        schreib(b, "G64 sss_einstieg(void)\n{\n    sss_rt_init(modul.umgebung, texte_daten, texte_bytes, modul.anzahl);\n"
            "    sss_rt_faden_vorbereiten(modul.umgebung);\n    Z u = (Z)sss_rt_umgebung_laden();\n");
        if (b->p.vorbereitung >= 0 && b->p.vorbereitung != b->p.start) schreib(b, "    vorbereiten(P(u));\n");
        schreib(b, "    sss_rt_modul_bereit();\n    %sf%lld(", r.rückgabe == SSS_TYP_EINHEIT ? "" : "return (G64)", (long long)b->p.start);
        for (int64_t i = 0; i < r.parameter; ++i)
        {
            schreib(b, b->e->ParameterTyp(b->lauf, b->p.start, i) == SSS_TYP_ZEIGER ? "(Z)sss_rt_alloka(64), " : "0, ");
        }
        schreib(b, "u);\n%s}\n", r.rückgabe == SSS_TYP_EINHEIT ? "    return 0;\n" : "");
    }
    schreib(b, "#endif\n");
}

#if defined(SSS_CLANG_WEB)
static void
übersetzen(bau_t* b)
{
    b->e->Ausgeben(b->lauf, (SSS_text_t){ b->c, (int64_t)b->länge });
}
#else
// --- Clang ---

#if defined(_WIN32)
// Pfade sind UTF-8, Windows nimmt sie so nur mit breiten Zeichen
static wchar_t*
breite_zeichen(const char* text)
{
    int n = MultiByteToWideChar(CP_UTF8, 0, text, -1, NULL, 0);
    wchar_t* erg = calloc((size_t)n + 1, sizeof(wchar_t));
    if (erg != NULL) MultiByteToWideChar(CP_UTF8, 0, text, -1, erg, n);
    return erg;
}
#endif

static FILE*
öffnen(const char* pfad, const char* art)
{
#if defined(_WIN32)
    wchar_t* p = breite_zeichen(pfad);
    wchar_t* a = breite_zeichen(art);
    FILE* erg = p != NULL && a != NULL ? _wfopen(p, a) : NULL;
    free(p);
    free(a);
    return erg;
#else
    return fopen(pfad, art);
#endif
}

static void
löschen(const char* pfad)
{
#if defined(_WIN32)
    wchar_t* p = breite_zeichen(pfad);
    if (p != NULL) _wremove(p);
    free(p);
#else
    remove(pfad);
#endif
}

static int
clang_rufen(const char* const* argumente)
{
#if defined(_WIN32)
    wchar_t* breite[16] = {0};
    int n = 0;
    for (; argumente[n] != NULL && n < 15; ++n)
    {
        char* zitat = malloc(strlen(argumente[n]) + 3); // _wspawnvp setzt keine Anführungszeichen
        if (zitat == NULL) return -1;
        sprintf(zitat, strchr(argumente[n], ' ') != NULL ? "\"%s\"" : "%s", argumente[n]);
        breite[n] = breite_zeichen(zitat);
        free(zitat);
    }
    int erg = (int)_wspawnvp(_P_WAIT, L"clang", (const wchar_t* const*)breite);
    while (n > 0) free(breite[--n]);
    return erg;
#else
    pid_t kind = fork();
    if (kind == 0)
    {
        execvp("clang", (char* const*)argumente);
        _exit(127);
    }
    int stand = -1;
    return kind > 0 && waitpid(kind, &stand, 0) == kind && WIFEXITED(stand) ? WEXITSTATUS(stand) : -1;
#endif
}

static void
übersetzen(bau_t* b)
{
    SSS_text_t ziel = b->e->Ausgabepfad(b->lauf);
    if (ziel.größe == 0)
    {
        return; // --check
    }
    size_t platz = (size_t)ziel.größe + 32;
    char* quelle = malloc(platz);
    char* objekt = malloc(platz);
    if (quelle == NULL || objekt == NULL)
    {
        free(quelle);
        free(objekt);
        return;
    }
    snprintf(quelle, platz, "%.*s.clang_tmp.c", (int)ziel.größe, ziel.daten);
    snprintf(objekt, platz, "%.*s.clang_tmp.o", (int)ziel.größe, ziel.daten);
    FILE* datei = öffnen(quelle, "wb");
    int gut = datei != NULL && fwrite(b->c, 1, b->länge, datei) == b->länge;
    gut = datei != NULL && fclose(datei) == 0 && gut;
    // -fwrapv und Genossen: SSS sagt genau, was geschieht, wo C es offen lässt
    const char* argumente[] = { "clang", "-c", "-O2", "-w", "-std=gnu17", "-fwrapv", "-fno-strict-aliasing",
        "-fno-delete-null-pointer-checks", "-ffp-contract=off", "-fno-math-errno",
        b->p.ziel == SSS_ZIEL_WINDOWS ? "--target=x86_64-pc-windows-msvc" : "--target=x86_64-linux-gnu",
        b->p.ziel == SSS_ZIEL_WINDOWS ? "-fms-extensions" : "-fPIC", "-o", objekt, quelle, NULL };
    if (!gut)
    {
        b->e->Melden(b->lauf, SSS_SCHWERE_FEHLER, NULL, TEXT_AUS("Das erzeugte C lässt sich nicht neben die Ausgabe schreiben."));
    }
    else if (clang_rufen(argumente) != 0 || (datei = öffnen(objekt, "rb")) == NULL)
    {
        b->e->Melden(b->lauf, SSS_SCHWERE_FEHLER, NULL, TEXT_AUS("Clang fehlt oder nimmt das erzeugte C nicht an."));
    }
    else
    {
        static char stück[65536];
        for (size_t n; (n = fread(stück, 1, sizeof(stück), datei)) > 0;)
        {
            b->e->Ausgeben(b->lauf, (SSS_text_t){ stück, (int64_t)n });
        }
        fclose(datei);
    }
    löschen(quelle);
    löschen(objekt);
    free(quelle);
    free(objekt);
}

#endif

// --- Exporte ---

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
#if defined(SSS_CLANG_WEB)
    e->Backend(lauf, SSS_LIEFERT_DATEI);
#else
    e->Backend(lauf, SSS_LIEFERT_OBJEKT);
    e->Kann(lauf, SSS_KANN_BIBLIOTHEK);
#endif
    e->Kann(lauf, SSS_KANN_FREMD);
    e->Kann(lauf, SSS_KANN_FREMD_SCHABLONE);
    e->Kann(lauf, SSS_KANN_GANZ128);
    e->Kann(lauf, SSS_KANN_BÜNDEL);
    // Alles, was `befehl` behandelt. Kommt ein neuer Befehl hinzu, fehlt er hier und wird gemeldet statt falsch übersetzt
    static const struct { uint32_t von, bis; } können[] = {
        { SSS_BEFEHL_KONST_GANZ, SSS_BEFEHL_WANDELN },
        { SSS_BEFEHL_ADD, SSS_BEFEHL_MATHE },
        { SSS_BEFEHL_GLEICH, SSS_BEFEHL_TEXT_VERGLEICHEN },
        { SSS_BEFEHL_ALLOKA, SSS_BEFEHL_SPEICHER_VERGLEICHEN },
        { SSS_BEFEHL_ATOMAR_LADEN, SSS_BEFEHL_ATOMAR_TAUSCHEN_WENN },
        { SSS_BEFEHL_FADEN_STARTEN, SSS_BEFEHL_FASER_DIENST },
        { SSS_BEFEHL_AUFRUF, SSS_BEFEHL_ERGEBNIS },
        { SSS_BEFEHL_UMGEBUNG_LADEN, SSS_BEFEHL_UMGEBUNG_MERKEN },
        { SSS_BEFEHL_AUSGABE, SSS_BEFEHL_PROZESSOR_KANN },
        { SSS_BEFEHL_STAPELVERLAUF, SSS_BEFEHL_STAPELVERLAUF },
        { SSS_BEFEHL_SPRUNG, SSS_BEFEHL_PANIK },
        { SSS_BEFEHL_KONST_BÜNDEL, SSS_BEFEHL_BÜNDEL_RECHNEN },
    };
    for (size_t i = 0; i < sizeof(können) / sizeof(können[0]); ++i)
    {
        for (uint32_t art = können[i].von; art <= können[i].bis; ++art)
        {
            e->KannBefehl(lauf, art);
        }
    }
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_backend(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    bau_t b = { .e = e, .lauf = lauf };
    e->Programm(lauf, &b.p);
    programm(&b);
    if (b.voll)
    {
        e->Melden(lauf, SSS_SCHWERE_FEHLER, NULL, TEXT_AUS("Der Speicher reicht nicht."));
    }
    else
    {
        übersetzen(&b);
    }
    free(b.c);
}
