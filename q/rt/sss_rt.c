/* SSS C-Laufzeitbibliothek (sss_rt) für das native x86-64-Backend.
 * Selbstständig (nur ISO-C17-Standardbibliothek + Win32 UTF-8-Konsole). */
#if !defined(_WIN32) && !defined(WIN32) && !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE // pthread und flockfile bei -std=c17
#endif
// Der Ersteller trägt diese Datei samt den beiden folgenden und sss_faser.h, das am Ende folgt, als einen Text in sich
// (x64_laufzeit_eingebettet in q/spf/x64.c). Eine weitere eigene Datei auch dort und in x64_laufzeit_objekt_pfad eintragen
#ifndef SSS_LAUFZEIT_H
#include "../erw/sss_laufzeit.h" // so steht dort nur, was hier stimmt
#endif
#ifndef SSS_128_H
#include "sss_128.h"
#endif
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32) || defined(WIN32)
#include <windows.h>
#endif
#if defined(__x86_64__) // sonst ist es WebAssembly (q/rt/sss_rt_web.c)
#include <cpuid.h>
#endif
#if defined(__wasm__)
#define flockfile(strom)   ((void)(strom)) // dort gibt es nur einen Faden
#define funlockfile(strom) ((void)(strom))
#endif

#define SSS_RT_ARENA_GRÖSSE (16ULL * 1024ULL * 1024ULL)

// Je Faden getrennt. Die laufende umgebung selbst steht im Register R15 des erzeugten Codes;
// hier liegt nur die beim Start angelegte. Neue Fäden richtet der Abschnitt »Fäden« unten ein.
static _Thread_local uint8_t*  sss_rt_arena = NULL;
static _Thread_local uint64_t  sss_rt_arena_kap = 0;
static _Thread_local uint64_t  sss_rt_arena_zugesagt = 0; // so viel davon ist benutzbar; mehr sagt erst sss_rt_arena_erweitern zu
static _Thread_local uint64_t  sss_rt_sp = 0;
static _Thread_local void*     sss_rt_umgebung = NULL;
static _Thread_local int64_t   sss_rt_ergebnisse[32]; // 16..31: obere Hälften von 128-Bit-Werten
// Was der Überwacher der Fasern von einem Faden wissen muss (sss_faser.h). Um jeden Aufruf in C schreibt der erzeugte Code
// hinein, über den Namen und mit diesen Versätzen (x64_fremd_anfang, x64_fremd_ende in q/spf/x64.c)
typedef struct
{
    int32_t in_c;    // führt gerade C aus
    int32_t ersetzt; // hat dabei vielleicht seinen Platz verloren; sieht nach jedem Aufruf nach
} sss_fremd_stand_t;
#if defined(_WIN32) || defined(WIN32)
// Dort braucht der Weg zu einer fadenlokalen Variable mehrere Befehle, und dazwischen könnte die Faser den Faden wechseln.
// Deshalb liegt der Stand in einem Platz von TlsAlloc: gs:[sss_rt_fremd_versatz]. Vor der ersten Faser liest ihn niemand, so
// lange ist es ArbitraryUserPointer, den Windows den Programmen überlässt
uint32_t sss_rt_fremd_versatz = 0x28;
#else
_Thread_local sss_fremd_stand_t sss_rt_fremd_stand;
#endif
// Zählt an der laufenden Faser, was sie an ihren Faden bindet (sss_faser.h)
static void sss_faser_am_faden(int dazu);
static void sss_faser_nicht_in_c(void); // am Anfang eines Einstiegs aus C
// Textpool: nach sss_rt_init nur noch gelesen, daher gemeinsam
static const char* const* sss_rt_texte_daten = NULL;
static const int64_t*     sss_rt_texte_längen = NULL;
static int64_t            sss_rt_texte_anzahl = 0;

static uint64_t
sss_rt_ausrichten(uint64_t wert, uint64_t ausrichtung)
{
    uint64_t rest = wert % ausrichtung;
    return rest == 0 ? wert : wert + (ausrichtung - rest);
}

static void sss_rt_abbruch(void); // nach einem Laufzeitfehler

void
sss_rt_panik_grund(int64_t grund)
{
    const char* meldung = "Laufzeitfehler: Panik ausgelöst";
    switch (grund)
    {
        case 1: meldung = "Laufzeitfehler: Ganzzahl-Überlauf"; break;
        case 2: meldung = "Laufzeitfehler: Division durch Null"; break;
        case 3: meldung = "Laufzeitfehler: Modulo durch Null"; break;
        case 4: meldung = "Laufzeitfehler: Speicherüberlauf bei Allokation"; break;
        case 5: meldung = "Laufzeitfehler: Ungültiger Speicherzugriff"; break;
        default: break;
    }
    fflush(stdout); // die Ausgabe des Programms steht vor der Meldung
    fprintf(stderr, "%s\n", meldung);
    fflush(stderr);
    sss_rt_abbruch();
}

void
sss_rt_panik_ende(void)
{
    fflush(stdout);
    sss_rt_abbruch();
}

void
sss_rt_leck_melden(int64_t offen, int64_t doppelt)
{
    if (offen == 0 && doppelt == 0) return;
    fflush(stdout);
    if (offen != 0) fprintf(stderr, "Warnung: Speicherleck, nicht freigegebene Blöcke aus umgebung/speicherwirt: %lld\n", (long long)offen);
    if (doppelt != 0) fprintf(stderr, "Warnung: Doppelte Freigaben über umgebung/speicherwirt: %lld\n", (long long)doppelt);
    fflush(stderr);
}

void
sss_rt_panik(int64_t text_id)
{
    fflush(stdout);
    if (text_id >= 0 && text_id < sss_rt_texte_anzahl &&
        sss_rt_texte_daten != NULL && sss_rt_texte_längen != NULL)
    {
        fprintf(stderr, "Laufzeitfehler: %.*s\n",
            (int)sss_rt_texte_längen[text_id],
            sss_rt_texte_daten[text_id] != NULL ? sss_rt_texte_daten[text_id] : "");
    }
    else
    {
        fprintf(stderr, "Laufzeitfehler: Panik ausgelöst\n");
    }
    fflush(stderr);
    sss_rt_abbruch();
}

// Rechnet das Programm mit Bündeln, steht der Aufruf vor allem anderen (x64_einstieg_erzeugen in q/spf/x64.c):
// Lieber eine klare Meldung als ein ungültiger Befehl mitten im Lauf
void
sss_rt_prozessor_pruefen(void)
{
#if defined(__x86_64__)
    static int geprüft = 0; // zwei Fäden zugleich prüfen höchstens doppelt
    if (geprüft)
    {
        return;
    }
    unsigned a = 0, b = 0, c = 0, d = 0;
    // SSE3, SSSE3, SSE4.1, SSE4.2 und POPCNT, zusammen x86-64-v2
    const unsigned nötig = 1U | 1U << 9 | 1U << 19 | 1U << 20 | 1U << 23;
    if (!__get_cpuid(1, &a, &b, &c, &d) || (c & nötig) != nötig)
    {
        fflush(stdout);
        fprintf(stderr, "Laufzeitfehler: Bündel brauchen einen Prozessor mit SSE4.2 (x86-64-v2)\n");
        fflush(stderr);
        sss_rt_abbruch();
    }
    geprüft = 1;
#endif
}

// `Prozessor/Kann`. Stufen wie SPF_prozessor_stufe_e: 0 kann jeder, 1 ist AVX2
int64_t
sss_rt_prozessor_kann(int64_t stufe)
{
#if defined(__x86_64__)
    static int avx2 = -1; // unbekannt; zwei Fäden zugleich fragen höchstens doppelt
    if (stufe != 1)
    {
        return stufe == 0;
    }
    if (avx2 < 0)
    {
        unsigned a = 0, b = 0, c = 0, d = 0;
        int kann = 0;
        const unsigned nötig = 1U << 27 | 1U << 28; // OSXSAVE und AVX
        if (__get_cpuid_max(0, 0) >= 7 && __get_cpuid(1, &a, &b, &c, &d) && (c & nötig) == nötig)
        {
            // Das Betriebssystem muss die ganzen Register sichern, wenn es den Faden wechselt
            unsigned sichert = 0, oben = 0;
            __asm__ __volatile__("xgetbv" : "=a"(sichert), "=d"(oben) : "c"(0));
            __cpuid_count(7, 0, a, b, c, d);
            kann = (sichert & 6U) == 6U && (b >> 5 & 1U) != 0;
        }
        avx2 = kann;
    }
    return avx2;
#else
    return stufe == 0;
#endif
}

void
sss_rt_init(
    int64_t umgebung_größe,
    const char* const* texte_daten,
    const int64_t* texte_längen,
    int64_t texte_anzahl)
{
#if defined(_WIN32) || defined(WIN32)
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);
#endif
    if (sss_rt_arena == NULL)
    {
        sss_rt_arena_kap = SSS_RT_ARENA_GRÖSSE;
        sss_rt_arena = (uint8_t*)calloc(1, (size_t)sss_rt_arena_kap);
        if (sss_rt_arena == NULL)
        {
            sss_rt_panik_grund(4);
        }
        sss_rt_arena_zugesagt = sss_rt_arena_kap;
    }
    sss_rt_sp = 16;
    memset(sss_rt_ergebnisse, 0, sizeof(sss_rt_ergebnisse));
    sss_rt_texte_daten = texte_daten;
    sss_rt_texte_längen = texte_längen;
    sss_rt_texte_anzahl = texte_anzahl;

    uint64_t umg_gr = umgebung_größe > 0 ? (uint64_t)umgebung_größe : 64ULL;
    uint64_t umg_adr = sss_rt_ausrichten(sss_rt_sp, 8);
    if (umg_adr + umg_gr > sss_rt_arena_kap)
    {
        sss_rt_panik_grund(4);
    }
    memset(sss_rt_arena + umg_adr, 0, (size_t)umg_gr);
    sss_rt_umgebung = sss_rt_arena + umg_adr;
    sss_rt_sp = sss_rt_ausrichten(umg_adr + umg_gr, 16);
}

// Die Arena eines Fadens oder einer Faser ist unter Windows nur reserviert; die des Hauptfadens und fremder Fäden ist von
// Anfang an ganz benutzbar
__attribute__((noinline)) static void
sss_rt_arena_erweitern(uint64_t bis)
{
    if (sss_rt_arena == NULL || bis > sss_rt_arena_kap)
    {
        sss_rt_panik_grund(4);
    }
#if defined(_WIN32) || defined(WIN32)
    uint64_t neu = sss_rt_ausrichten(bis, 64 * 1024);
    if (neu > sss_rt_arena_kap) neu = sss_rt_arena_kap;
    if (VirtualAlloc(sss_rt_arena, (SIZE_T)neu, MEM_COMMIT, PAGE_READWRITE) == NULL)
    {
        sss_rt_panik_grund(4);
    }
    sss_rt_arena_zugesagt = neu;
#endif
}

void*
sss_rt_alloka(int64_t größe)
{
    uint64_t gr = größe > 0 ? (uint64_t)größe : 8ULL;
    uint64_t adr = sss_rt_ausrichten(sss_rt_sp, 8);
    if (adr + gr > sss_rt_arena_zugesagt)
    {
        sss_rt_arena_erweitern(adr + gr);
    }
    memset(sss_rt_arena + adr, 0, (size_t)gr);
    sss_rt_sp = adr + gr;
    return sss_rt_arena + adr;
}

int64_t
sss_rt_marke_laden(void)
{
    return (int64_t)sss_rt_sp;
}

void
sss_rt_marke_setzen(int64_t marke)
{
    if (marke >= 16 && (uint64_t)marke <= sss_rt_arena_kap)
    {
        sss_rt_sp = (uint64_t)marke;
    }
}

void*
sss_rt_umgebung_laden(void)
{
    return sss_rt_umgebung;
}

// Callbacks (k/ffi.md 5.5): Jeder fremde Aufruf merkt sich die umgebung des Fadens (R15); der Einstieg eines
// Callbacks holt sie hier wieder. Ein Faden ohne Arena führt kein SSS aus und kann keinen Callback bedienen.
static _Thread_local void* sss_rt_umgebung_gemerkt = NULL;

void
sss_rt_umgebung_merken(void* umgebung)
{
    sss_rt_umgebung_gemerkt = umgebung;
}

void*
sss_rt_callback_betreten(void)
{
    if (sss_rt_arena == NULL)
    {
        fprintf(stderr,
            "Laufzeitfehler: Callback aus einem Faden, der kein SSS ausführt (Callbacks aus fremden Fäden werden noch nicht unterstützt)\n");
        fflush(stderr);
        sss_rt_abbruch();
    }
    // Darunter liegt ein Rahmen in C, und der rechnet damit, dass der Faden derselbe bleibt
    sss_faser_am_faden(1);
    sss_faser_nicht_in_c();
    return sss_rt_umgebung_gemerkt != NULL ? sss_rt_umgebung_gemerkt : sss_rt_umgebung;
}

void
sss_rt_ergebnis_setzen(int64_t idx, int64_t wert)
{
    if (idx >= 0 && idx < 32)
    {
        sss_rt_ergebnisse[idx] = wert;
    }
}

int64_t
sss_rt_ergebnis_laden(int64_t idx)
{
    if (idx >= 0 && idx < 32)
    {
        return sss_rt_ergebnisse[idx];
    }
    return 0;
}

void
sss_rt_kopieren(void* ziel, const void* quelle, int64_t größe)
{
    if (größe <= 0)
    {
        return;
    }
    if (ziel == NULL || quelle == NULL)
    {
        sss_rt_panik_grund(5);
    }
    memmove(ziel, quelle, (size_t)größe);
}

// `ungenutzt` hält die Aufrufform von sss_rt_kopieren (Ziel; Quelle; Größe)
void
sss_rt_nullen(void* ziel, const void* ungenutzt, int64_t größe)
{
    (void)ungenutzt;
    if (größe <= 0)
    {
        return;
    }
    if (ziel == NULL)
    {
        sss_rt_panik_grund(5);
    }
    memset(ziel, 0, (size_t)größe);
}

void
sss_rt_speicher_setzen(void* ziel, int64_t wert, int64_t größe)
{
    if (größe <= 0)
    {
        return;
    }
    if (ziel == NULL)
    {
        sss_rt_panik_grund(5);
    }
    memset(ziel, (int)(wert & 0xFF), (size_t)größe);
}

int64_t
sss_rt_speicher_vergleichen(const void* a, const void* b, int64_t größe)
{
    if (größe <= 0)
    {
        return 0;
    }
    if (a == NULL || b == NULL)
    {
        sss_rt_panik_grund(5);
    }
    int r = memcmp(a, b, (size_t)größe);
    return r < 0 ? -1 : (r > 0 ? 1 : 0);
}

double
sss_rt_mathe_wurzel(double x)
{
    return sqrt(x);
}

double
sss_rt_mathe_sin(double x)
{
    return sin(x);
}

double
sss_rt_mathe_kos(double x)
{
    return cos(x);
}

double
sss_rt_mathe_tan(double x)
{
    return tan(x);
}

double
sss_rt_mathe_asin(double x)
{
    return asin(x);
}

double
sss_rt_mathe_akos(double x)
{
    return acos(x);
}

double
sss_rt_mathe_atan(double x)
{
    return atan(x);
}

double
sss_rt_mathe_exp(double x)
{
    return exp(x);
}

double
sss_rt_mathe_log(double x)
{
    return log(x);
}

double
sss_rt_mathe_log2(double x)
{
    return log2(x);
}

double
sss_rt_mathe_log10(double x)
{
    return log10(x);
}

double
sss_rt_mathe_boden(double x)
{
    return floor(x);
}

double
sss_rt_mathe_decke(double x)
{
    return ceil(x);
}

double
sss_rt_mathe_runde(double x)
{
    return round(x);
}

double
sss_rt_mathe_abs(double x)
{
    return fabs(x);
}

double
sss_rt_mathe_atan2(double x, double y)
{
    return atan2(x, y);
}

double
sss_rt_mathe_potenz(double x, double y)
{
    return pow(x, y);
}

void
sss_rt_ausgabe_anfang(void)
{
    sss_rt_fremd_anfang(); // eine volle Leitung hält die Ausgabe auf
#if defined(_WIN32) || defined(WIN32)
    _lock_file(stdout);
#else
    flockfile(stdout);
#endif
    sss_faser_am_faden(1); // die Sperre gehört dem Faden
}

void
sss_rt_ausgabe_ende(void)
{
    fputc('\n', stdout);
#if defined(_WIN32) || defined(WIN32)
    _unlock_file(stdout);
#else
    funlockfile(stdout);
#endif
    sss_faser_am_faden(-1);
    sss_rt_fremd_ende();
}

static void
sss_rt_dezimal_debug_text(char* b, double w, int einfach)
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

void
sss_rt_ausgabe_teil_ganz(int64_t wert)
{
    printf("%lld", (long long)wert);
}

void
sss_rt_ausgabe_teil_nat(uint64_t wert)
{
    printf("%llu", (unsigned long long)wert);
}

void
sss_rt_ausgabe_teil_d32(double wert)
{
    char b[64];
    sss_rt_dezimal_debug_text(b, wert, 1);
    fputs(b, stdout);
}

void
sss_rt_ausgabe_teil_d64(double wert)
{
    char b[64];
    sss_rt_dezimal_debug_text(b, wert, 0);
    fputs(b, stdout);
}

void
sss_rt_ausgabe_ganz(int64_t wert)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_ganz(wert);
    sss_rt_ausgabe_ende();
}

void
sss_rt_ausgabe_nat(uint64_t wert)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_nat(wert);
    sss_rt_ausgabe_ende();
}

void
sss_rt_ausgabe_d32(double wert)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_d32(wert);
    sss_rt_ausgabe_ende();
}

void
sss_rt_ausgabe_dezimal(double wert)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_d64(wert);
    sss_rt_ausgabe_ende();
}

void
sss_rt_roh_ausgabe(const uint8_t* sicht)
{
    uint64_t daten = 0; // auch mit 32 Bit breiten Zeigern liegen im Speicher 8 Bytes
    uint64_t länge = 0;
    if (sicht != NULL)
    {
        memcpy(&daten, sicht, 8);
        memcpy(&länge, sicht + 8, 8);
    }
    if (länge > 0 && daten != 0)
    {
        sss_rt_fremd_anfang();
        fwrite((const void*)(uintptr_t)daten, 1, (size_t)länge, stdout);
        sss_rt_fremd_ende();
    }
}

// Aufbau wie `Dezimalpuffer` in std/ea.sss: wert, stellen, einfach, länge, bytes[512].
// stellen < 0: kürzeste Darstellung, die denselben Wert ergibt (ohne Exponent).
void
sss_rt_dezimal_bytes(uint8_t* p)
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

void
sss_rt_128_rechnen(int64_t art, sss_u128* ziel, const sss_u128* a, const sss_u128* b)
{
    int status = sss_128_rechnen((int)(art & 255), ziel, *a, *b, (int)((art >> 8) & 1), (int)((art >> 9) & 1));
    if (status != SSS_128_OK) sss_rt_panik_grund(status);
}

// Wie sss_rt_128_rechnen, meldet den Grund aber dem Aufrufer (umgebung/panik_steuerung)
int64_t
sss_rt_128_versuchen(int64_t art, sss_u128* ziel, const sss_u128* a, const sss_u128* b)
{
    return sss_128_rechnen((int)(art & 255), ziel, *a, *b, (int)((art >> 8) & 1), (int)((art >> 9) & 1));
}

double
sss_rt_128_nach_d64(const sss_u128* a, int64_t vorzeichen)
{
    return sss_128_nach_double(*a, (int)vorzeichen);
}

void
sss_rt_128_von_d64(int64_t bits, sss_u128* ziel, int64_t vorzeichen)
{
    double d;
    memcpy(&d, &bits, 8);
    *ziel = sss_128_von_double(d, (int)vorzeichen);
}

void
sss_rt_ausgabe_teil_128(const sss_u128* a, int64_t vorzeichen)
{
    char text[48];
    sss_128_text(text, *a, (int)vorzeichen);
    fputs(text, stdout);
}

void
sss_rt_ausgabe_128(const sss_u128* a, int64_t vorzeichen)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_128(a, vorzeichen);
    sss_rt_ausgabe_ende();
}

void
sss_rt_ausgabe_teil_bool(int64_t wert)
{
    fputs(wert != 0 ? "wahr" : "unwahr", stdout);
}

void
sss_rt_ausgabe_bool(int64_t wert)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_bool(wert);
    sss_rt_ausgabe_ende();
}

// Ein `Text`-Wert liegt wie `[]N8` als Verbund im Speicher; die Funktionen bekommen seine Adresse
void
sss_rt_ausgabe_roh_text(const sss_rt_text_t* text)
{
    if (text != NULL && text->länge > 0 && text->daten != NULL)
    {
        fwrite(text->daten, 1, (size_t)text->länge, stdout);
    }
}

void
sss_rt_ausgabe_teil_text(const sss_rt_text_t* text)
{
    fwrite("\xC2\xBB", 1, 2, stdout);
    if (text != NULL && text->länge > 0 && text->daten != NULL)
    {
        int64_t len = text->länge;
        const char* daten = text->daten;
        int64_t start = 0;
        for (int64_t i = 0; i < len; ++i)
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
                    fwrite(daten + start, 1, (size_t)(i - start), stdout);
                }
                fwrite(ersatz, 1, 2, stdout);
                start = i + 1;
            }
        }
        if (len > start)
        {
            fwrite(daten + start, 1, (size_t)(len - start), stdout);
        }
    }
    fwrite("\xC2\xAB", 1, 2, stdout);
}

void
sss_rt_ausgabe_text(const sss_rt_text_t* text)
{
    sss_rt_ausgabe_anfang();
    sss_rt_ausgabe_teil_text(text);
    sss_rt_ausgabe_ende();
}

// »Panik(meldung)«: die Meldung ist zur Laufzeit ein beliebiger Text
void
sss_rt_panik_text(const sss_rt_text_t* text)
{
    fflush(stdout);
    fprintf(stderr, "Laufzeitfehler: %.*s\n", (int)text->länge, text->länge > 0 ? text->daten : "");
    fflush(stderr);
    sss_rt_abbruch();
}

void
sss_rt_protokoll_zeile(const sss_rt_text_t* stufe, const sss_rt_text_t* nachricht)
{
    fflush(stdout);
    fprintf(stderr, "%.*s: %.*s\n", (int)stufe->länge, stufe->länge > 0 ? stufe->daten : "",
        (int)nachricht->länge, nachricht->länge > 0 ? nachricht->daten : "");
    fflush(stderr);
}

// --- Stapelverlauf ---

typedef struct sss_rt_ruf_t
{
    sss_rt_text_t routine;
    sss_rt_text_t datei;
    uint32_t zeile;
    uint32_t spalte;
    uint64_t füllung; // SSS richtet Texte auf 16 Byte aus
} sss_rt_ruf_t; // Rufstelle in std/kern.sss

typedef struct sss_rt_rufort_t
{
    uint32_t versatz; // Rücksprungadresse, ab `code`
    int32_t stelle;   // Index + 1 in `stellen`; 0: nicht nennen
} sss_rt_rufort_t;

typedef struct sss_rt_rufstelle_t
{
    int32_t routine; // Nummer in `texte`; -1: bis hierher Gesammeltes gehört nicht zum Verlauf
    int32_t datei;
    int32_t zeile;
    int32_t spalte;
    int32_t außen;   // Index + 1 der Stelle, an der sie eingebettet ist, 0: keine
} sss_rt_rufstelle_t;

typedef struct sss_rt_ruftafel_t
{
    const char* code;
    const struct { int64_t anzahl; sss_rt_rufort_t orte[]; }* rufe; // aufsteigend nach `versatz`
    const sss_rt_text_t* texte;
    const sss_rt_rufstelle_t* stellen;
} sss_rt_ruftafel_t;

#if !defined(__wasm__) // dort ist der Aufrufstapel nicht zu lesen
// Folgt den Rahmenzeigern ab `rahmen`, dem des Aufrufers: Dort steht der Zeiger des nächsten Rahmens, darüber die
// Rücksprungadresse. Liegt die nicht in der Tafel, rief C (Start, Faden, Rückruf), und sein RBP muss kein Rahmen sein
int64_t
sss_rt_stapelverlauf(sss_rt_ruf_t* ziel, int64_t platz, void* const* rahmen, const sss_rt_ruftafel_t* tafel)
{
    int64_t anzahl = 0;
    const char* rück = (const char*)__builtin_return_address(0);
    for (;;)
    {
        uint64_t versatz = (uint64_t)((uintptr_t)rück - (uintptr_t)tafel->code);
        int64_t unten = 0;
        int64_t oben = tafel->rufe->anzahl;
        while (unten < oben)
        {
            int64_t mitte = (unten + oben) / 2;
            if (tafel->rufe->orte[mitte].versatz < versatz) unten = mitte + 1;
            else oben = mitte;
        }
        if (unten == tafel->rufe->anzahl || tafel->rufe->orte[unten].versatz != versatz)
        {
            return anzahl;
        }
        for (int32_t s = tafel->rufe->orte[unten].stelle; s > 0; s = tafel->stellen[s - 1].außen)
        {
            const sss_rt_rufstelle_t* stelle = &tafel->stellen[s - 1];
            if (stelle->routine < 0)
            {
                anzahl = 0;
                continue;
            }
            if (anzahl < platz)
            {
                ziel[anzahl].routine = tafel->texte[stelle->routine];
                ziel[anzahl].datei = tafel->texte[stelle->datei];
                ziel[anzahl].zeile = (uint32_t)stelle->zeile;
                ziel[anzahl].spalte = (uint32_t)stelle->spalte;
            }
            anzahl += 1;
        }
        rück = (const char*)rahmen[1];
        rahmen = (void* const*)rahmen[0];
    }
}
#endif

// -1, 0 oder 1; byteweise, bei UTF-8 also in der Reihenfolge der Codepunkte
int64_t
sss_rt_text_vergleich(const sss_rt_text_t* a, const sss_rt_text_t* b)
{
    int64_t gemeinsam = a->länge < b->länge ? a->länge : b->länge;
    int v = gemeinsam > 0 ? memcmp(a->daten, b->daten, (size_t)gemeinsam) : 0;
    if (v != 0)
    {
        return v < 0 ? -1 : 1;
    }
    return (a->länge > b->länge) - (a->länge < b->länge);
}


// Fäden {{{
// Die Liste der Fäden führt die Laufzeit selbst: so fällt doppeltes oder vergessenes Warten auf.
#if defined(_WIN32) || defined(WIN32)
#include <process.h>
typedef uintptr_t sss_faden_os_kennung_t;
static SRWLOCK sss_faden_sperre = SRWLOCK_INIT;
#define SSS_FADEN_SPERREN()    AcquireSRWLockExclusive(&sss_faden_sperre)
#define SSS_FADEN_ENTSPERREN() ReleaseSRWLockExclusive(&sss_faden_sperre)
#else
#if defined(__wasm__)
// Dort gibt es nur einen Faden: Die Sperren tun nichts, und keiner lässt sich starten
typedef int pthread_t;
typedef int pthread_mutex_t;
typedef int pthread_attr_t;
typedef int pthread_key_t;
#define PTHREAD_MUTEX_INITIALIZER 0
#define pthread_mutex_lock(sperre)        ((void)(sperre))
#define pthread_mutex_unlock(sperre)      ((void)(sperre))
#define pthread_attr_init(merkmale)       (*(merkmale) = 0)
#define pthread_attr_setstacksize(merkmale, größe) ((void)(größe), 0)
#define pthread_attr_destroy(merkmale)    ((void)(merkmale))
#define pthread_create(kennung, merkmale, einstieg, faden) ((void)(einstieg), 1)
#define pthread_join(kennung, ergebnis)   ((void)(kennung))
#define pthread_detach(kennung)           ((void)(kennung))
#define pthread_key_create(schlüssel, destruktor) ((void)(destruktor), 1)
#define pthread_setspecific(schlüssel, wert) ((void)(wert))
#else
#include <pthread.h>
#include <sys/mman.h>
#include <sys/resource.h>
#endif
typedef pthread_t sss_faden_os_kennung_t;
static pthread_mutex_t sss_faden_sperre = PTHREAD_MUTEX_INITIALIZER;
#define SSS_FADEN_SPERREN()    pthread_mutex_lock(&sss_faden_sperre)
#define SSS_FADEN_ENTSPERREN() pthread_mutex_unlock(&sss_faden_sperre)
#endif

// Vom Ersteller erzeugt: setzt R15 auf die umgebung und ruft die SSS-Routine

enum { SSS_FADEN_OFFEN = 1, SSS_FADEN_WIRD_ERWARTET, SSS_FADEN_LOSGELÖST, SSS_FADEN_BEENDET };

typedef struct sss_faden_t
{
    void* routine;
    void* daten;
    uint8_t* umgebung;
    uint8_t* stapel;
    uint64_t stapel_größe;
    int64_t kennung;
    int64_t starter; // Kennung des Fadens, der ihn gestartet hat
    int zustand;
    int fertig; // die Routine ist zurückgekehrt (unter `sss_faden_sperre`)
    sss_faden_os_kennung_t os_kennung;
} sss_faden_t;

static sss_faden_t** sss_fäden = NULL;
static int64_t sss_fäden_anzahl = 0;
static int64_t sss_fäden_platz = 0;
static uint32_t sss_nächster_faden_index = 1; // atomar, auch für Fasern
#define SSS_FADEN_KENNUNG_FASER (-1) // auf einem Arbeiterfaden: Was eine Faser startet, endet wie sie spätestens mit dem Programm
static _Thread_local int64_t sss_eigene_kennung = 0; // Hauptfaden: 0
static uint64_t sss_umgebung_größe = 64;

static void
sss_faden_panik(const char* meldung)
{
    fprintf(stderr, "Laufzeitfehler: %s\n", meldung);
    fflush(stderr);
    sss_rt_abbruch();
}

// Läuft nach N32/MAX um; 0 bleibt der Hauptfaden
static uint32_t
sss_faden_index_neu(void)
{
    uint32_t index = 0;
    while (index == 0)
    {
        index = __atomic_fetch_add(&sss_nächster_faden_index, 1, __ATOMIC_RELAXED);
    }
    return index;
}

void
sss_rt_faden_vorbereiten(int64_t umgebung_größe)
{
    sss_umgebung_größe = umgebung_größe > 0 ? (uint64_t)umgebung_größe : 64;
}

// Genullter Speicher, der erst etwas kostet, wenn jemand ihn benutzt. Unter Windows ist er nur reserviert, und
// sss_rt_arena_erweitern sagt ihn zu; überall sonst ist er sofort benutzbar. NULL, wenn das Betriebssystem nichts hergibt
static uint8_t*
sss_faden_arena_holen(uint64_t größe)
{
#if defined(_WIN32) || defined(WIN32)
    return (uint8_t*)VirtualAlloc(NULL, (SIZE_T)größe, MEM_RESERVE, PAGE_READWRITE);
#elif defined(__wasm__)
    return (uint8_t*)calloc(1, (size_t)größe);
#else
    void* arena = mmap(NULL, (size_t)größe, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
    return arena != MAP_FAILED ? (uint8_t*)arena : NULL;
#endif
}

static void
sss_faden_arena_freigeben(uint8_t* arena, uint64_t größe)
{
    (void)größe;
    if (arena == NULL) return;
#if defined(_WIN32) || defined(WIN32)
    VirtualFree(arena, 0, MEM_RELEASE);
#elif defined(__wasm__)
    free(arena);
#else
    munmap(arena, (size_t)größe);
#endif
}

// Unter `sss_faden_sperre`. Der Eintrag selbst bleibt, damit späteres Warten auffällt.
static void
sss_faden_abräumen(sss_faden_t* faden)
{
    faden->zustand = SSS_FADEN_BEENDET;
    sss_faden_arena_freigeben(faden->stapel, faden->stapel_größe);
    free(faden->umgebung);
    faden->stapel = NULL;
    faden->umgebung = NULL;
}

static void
sss_faden_laufen(sss_faden_t* faden)
{
    sss_eigene_kennung = faden->kennung;
    sss_rt_arena = faden->stapel;
    sss_rt_arena_kap = faden->stapel_größe;
#if defined(_WIN32) || defined(WIN32)
    sss_rt_arena_zugesagt = 0;
#else
    sss_rt_arena_zugesagt = faden->stapel_größe;
#endif
    sss_rt_sp = 16;
    sss_rt_umgebung = faden->umgebung;
    sss_faden_schale(faden->routine, faden->daten, faden->umgebung);
    sss_rt_arena = NULL;
    sss_rt_arena_kap = 0;
    sss_rt_arena_zugesagt = 0;

    SSS_FADEN_SPERREN();
    faden->fertig = 1;
    if (faden->zustand == SSS_FADEN_LOSGELÖST) sss_faden_abräumen(faden);
    SSS_FADEN_ENTSPERREN();
}

#if defined(_WIN32) || defined(WIN32)
static unsigned __stdcall
sss_faden_einstieg(void* argument)
{
    sss_faden_laufen((sss_faden_t*)argument);
    return 0;
}
#else
static void*
sss_faden_einstieg(void* argument)
{
    sss_faden_laufen((sss_faden_t*)argument);
    return NULL;
}
#endif

// Der Systemstapel nimmt die Rahmen mit den lokalen Verbunden auf, dazu C-Aufrufe
static int
sss_faden_erzeugen(sss_faden_t* faden, uint64_t größe)
{
    uint64_t system = größe + (größe < 256 * 1024 ? 256 * 1024 : größe);
    if (system > 0x7FFFFFFFu && größe <= 0x7FFFFFFFu) system = 0x7FFF0000u;
#if defined(_WIN32) || defined(WIN32)
    if (system > 0x7FFFFFFFu) return 0;
    faden->os_kennung = _beginthreadex(NULL, (unsigned)system, sss_faden_einstieg, faden,
        STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
    return faden->os_kennung != 0;
#else
    pthread_attr_t merkmale;
    if (pthread_attr_init(&merkmale) != 0) return 0;
    int gut = pthread_attr_setstacksize(&merkmale, (size_t)system) == 0 &&
        pthread_create(&faden->os_kennung, &merkmale, sss_faden_einstieg, faden) == 0;
    pthread_attr_destroy(&merkmale);
    return gut;
#endif
}

// Liefert die Kennung (ab 1) oder 0, wenn der Faden nicht gestartet werden konnte
int64_t
sss_rt_faden_starten(void* routine, void* daten, uint64_t stapel_größe, const void* umgebung)
{
    if (routine == NULL) sss_faden_panik("Faden mit leerem Routinenwert gestartet");
    uint64_t größe = stapel_größe < 4096 ? 4096 : stapel_größe;

    sss_faden_t* faden = (sss_faden_t*)calloc(1, sizeof(sss_faden_t));
    if (faden == NULL) return 0;
    faden->routine = routine;
    faden->daten = daten;
    faden->stapel_größe = größe;
    faden->stapel = größe <= (uint64_t)INT32_MAX ? sss_faden_arena_holen(größe) : NULL;
    faden->umgebung = (uint8_t*)calloc(1, (size_t)sss_umgebung_größe);

    int64_t kennung = 0;
    SSS_FADEN_SPERREN();
    if (faden->stapel != NULL && faden->umgebung != NULL && sss_fäden_anzahl == sss_fäden_platz)
    {
        int64_t platz = sss_fäden_platz > 0 ? sss_fäden_platz * 2 : 16;
        sss_faden_t** mehr = (sss_faden_t**)realloc(sss_fäden, (size_t)platz * sizeof(sss_faden_t*));
        if (mehr != NULL)
        {
            sss_fäden = mehr;
            sss_fäden_platz = platz;
        }
    }
    if (faden->stapel != NULL && faden->umgebung != NULL && sss_fäden_anzahl < sss_fäden_platz)
    {
        // Kopie der umgebung vom Startzeitpunkt: eigener thread_index
        memcpy(faden->umgebung, umgebung, (size_t)sss_umgebung_größe);
        faden->kennung = sss_fäden_anzahl + 1;
        faden->starter = sss_eigene_kennung;
        uint32_t index = sss_faden_index_neu();
        memcpy(faden->umgebung, &index, sizeof(index));
        faden->zustand = SSS_FADEN_OFFEN;
        if (sss_faden_erzeugen(faden, größe))
        {
            sss_fäden[sss_fäden_anzahl++] = faden;
            kennung = faden->kennung;
        }
    }
    SSS_FADEN_ENTSPERREN();

    if (kennung == 0)
    {
        sss_faden_arena_freigeben(faden->stapel, größe);
        free(faden->umgebung);
        free(faden);
    }
    return kennung;
}

void
sss_rt_faden_warten(int64_t kennung)
{
    SSS_FADEN_SPERREN();
    sss_faden_t* faden = (kennung > 0 && kennung <= sss_fäden_anzahl) ? sss_fäden[kennung - 1] : NULL;
    int zustand = faden != NULL ? faden->zustand : 0;
    if (zustand == SSS_FADEN_OFFEN && kennung != sss_eigene_kennung) faden->zustand = SSS_FADEN_WIRD_ERWARTET;
    SSS_FADEN_ENTSPERREN();

    if (faden == NULL) sss_faden_panik("Warten auf einen Faden, der nie gestartet wurde");
    if (kennung == sss_eigene_kennung) sss_faden_panik("Ein Faden kann nicht auf sich selbst warten");
    if (zustand == SSS_FADEN_LOSGELÖST) sss_faden_panik("Warten auf einen losgelösten Faden");
    if (zustand != SSS_FADEN_OFFEN) sss_faden_panik("Auf diesen Faden wurde schon gewartet");

    sss_rt_fremd_anfang();
#if defined(_WIN32) || defined(WIN32)
    WaitForSingleObject((HANDLE)faden->os_kennung, INFINITE);
    CloseHandle((HANDLE)faden->os_kennung);
#else
    pthread_join(faden->os_kennung, NULL);
#endif
    sss_rt_fremd_ende();

    SSS_FADEN_SPERREN();
    sss_faden_abräumen(faden);
    SSS_FADEN_ENTSPERREN();
}

// Ab jetzt räumt sich der Faden selbst ab; mit dem Programm endet auch er
void
sss_rt_faden_loslösen(int64_t kennung)
{
    SSS_FADEN_SPERREN();
    sss_faden_t* faden = (kennung > 0 && kennung <= sss_fäden_anzahl) ? sss_fäden[kennung - 1] : NULL;
    int gut = faden != NULL && faden->zustand == SSS_FADEN_OFFEN;
    if (gut)
    {
#if defined(_WIN32) || defined(WIN32)
        CloseHandle((HANDLE)faden->os_kennung);
#else
        pthread_detach(faden->os_kennung);
#endif
        faden->zustand = SSS_FADEN_LOSGELÖST;
        if (faden->fertig) sss_faden_abräumen(faden);
    }
    SSS_FADEN_ENTSPERREN();
    if (faden == NULL) sss_faden_panik("Loslösen eines Fadens, der nie gestartet wurde");
    if (!gut) sss_faden_panik("Dieser Faden ist schon losgelöst, oder es wurde auf ihn gewartet");
}

// Was die Laufzeit je Faden führt, wandert mit der Faser (sss_faser.h)
typedef struct
{
    uint8_t* arena;
    uint64_t arena_kap;
    uint64_t arena_zugesagt;
    uint64_t sp;
    void*    umgebung;
    void*    umgebung_gemerkt;
    int64_t  ergebnisse[32];
} sss_rt_zustand_t;

#if !defined(__wasm__)
static void
sss_rt_zustand_lesen(sss_rt_zustand_t* z)
{
    z->arena = sss_rt_arena;
    z->arena_kap = sss_rt_arena_kap;
    z->arena_zugesagt = sss_rt_arena_zugesagt;
    z->sp = sss_rt_sp;
    z->umgebung = sss_rt_umgebung;
    z->umgebung_gemerkt = sss_rt_umgebung_gemerkt;
    memcpy(z->ergebnisse, sss_rt_ergebnisse, sizeof(z->ergebnisse));
}

static void
sss_rt_zustand_setzen(const sss_rt_zustand_t* z)
{
    sss_rt_arena = z->arena;
    sss_rt_arena_kap = z->arena_kap;
    sss_rt_arena_zugesagt = z->arena_zugesagt;
    sss_rt_sp = z->sp;
    sss_rt_umgebung = z->umgebung;
    sss_rt_umgebung_gemerkt = z->umgebung_gemerkt;
    memcpy(sss_rt_ergebnisse, z->ergebnisse, sizeof(z->ergebnisse));
}
#endif

#if !defined(SSS_RT_BIBLIOTHEK)
static int64_t sss_faser_lebende(void);
#endif

static void
sss_rt_abbruch(void)
{
#if !defined(SSS_RT_BIBLIOTHEK)
    // `exit` räumt die C-Laufzeit ab, in die andere noch schreiben, etwa weil sie im selben Augenblick scheitern
    if (__atomic_load_n(&sss_fäden_anzahl, __ATOMIC_RELAXED) > 0 || sss_faser_lebende() > 0)
    {
        fflush(stdout);
        fflush(stderr);
        _Exit(1);
    }
#endif
    exit(1);
}

#if !defined(SSS_RT_BIBLIOTHEK)
// Ob er selbst oder einer der Fäden, von denen er abstammt, losgelöst ist und noch läuft oder ob ihn eine Faser gestartet hat (unter `sss_faden_sperre`)
static int
sss_faden_gehört_losgelöstem(const sss_faden_t* faden)
{
    while (faden->zustand != SSS_FADEN_LOSGELÖST)
    {
        if (faden->starter == 0) return 0;
        if (faden->starter == SSS_FADEN_KENNUNG_FASER) return 1;
        faden = sss_fäden[faden->starter - 1];
    }
    return 1;
}

// Beim Ende von `Ausführen`, das keine Faser abwartet: auf jeden Faden muss gewartet worden sein, außer er ist losgelöst
static void
sss_faden_abschluss(int64_t ergebnis)
{
    SSS_FADEN_SPERREN();
    int offen = 0;
    int losgelöst = 0;
    for (int64_t i = 0; i < sss_fäden_anzahl; ++i)
    {
        int gehört = sss_faden_gehört_losgelöstem(sss_fäden[i]);
        losgelöst = losgelöst || gehört;
        offen = offen || (sss_fäden[i]->zustand != SSS_FADEN_BEENDET && !gehört);
    }
    SSS_FADEN_ENTSPERREN();
    if (offen)
    {
        fflush(stdout);
        sss_faden_panik("Das Programm endet, ohne auf alle Fäden gewartet zu haben");
    }
    if (losgelöst || sss_faser_lebende() > 0)
    {
        // Sie laufen noch und benutzen den Speicher des Programms: sofort beenden, ohne ihn freizugeben
        fflush(stdout);
        fflush(stderr);
        _Exit((int)ergebnis);
    }
    for (int64_t i = 0; i < sss_fäden_anzahl; ++i)
    {
        free(sss_fäden[i]);
    }
    free(sss_fäden);
}
#endif
// }}}

// Export-Laufzeit (k/ffi.md 5.6) {{{
// Die Modulbeschreibung vom Backend ist sss_rt_modul_t: fünf Felder zu 8 Bytes.
#if defined(_WIN32) || defined(WIN32)
static SRWLOCK sss_export_sperre = SRWLOCK_INIT;
#define SSS_EXPORT_SPERREN()    AcquireSRWLockExclusive(&sss_export_sperre)
#define SSS_EXPORT_ENTSPERREN() ReleaseSRWLockExclusive(&sss_export_sperre)
static DWORD sss_fls_slot = FLS_OUT_OF_INDEXES;
static int sss_fls_bereit = 0;
static _Thread_local int sss_rt_fremdfaden_besitzt = 0;
static volatile LONG64 sss_fremdfäden_aktiv = 0;
#else
static pthread_mutex_t sss_export_sperre = PTHREAD_MUTEX_INITIALIZER;
#define SSS_EXPORT_SPERREN()    pthread_mutex_lock(&sss_export_sperre)
#define SSS_EXPORT_ENTSPERREN() pthread_mutex_unlock(&sss_export_sperre)
static pthread_key_t sss_fremdfaden_schlüssel;
static int sss_fremdfaden_schlüssel_bereit = 0;
static int64_t sss_fremdfäden_aktiv = 0;
#endif

static int sss_modul_initialisiert = 0;
static uint8_t* sss_basis_umgebung = NULL;

#if defined(_WIN32) || defined(WIN32)
static void WINAPI
sss_fls_destruktor(void* daten)
{
    if (daten == NULL)
    {
        return;
    }
    if (daten == (void*)sss_rt_arena)
    {
        sss_rt_arena = NULL;
        sss_rt_arena_kap = 0;
        sss_rt_arena_zugesagt = 0;
        sss_rt_sp = 0;
        sss_rt_umgebung = NULL;
        sss_rt_umgebung_gemerkt = NULL;
        sss_rt_fremdfaden_besitzt = 0;
    }
    InterlockedDecrement64(&sss_fremdfäden_aktiv);
    free(daten);
}
#else
static void
sss_fremdfaden_destruktor(void* daten)
{
    if (daten == NULL)
    {
        return;
    }
    if (daten == (void*)sss_rt_arena)
    {
        sss_rt_arena = NULL;
        sss_rt_arena_kap = 0;
        sss_rt_arena_zugesagt = 0;
        sss_rt_sp = 0;
        sss_rt_umgebung = NULL;
        sss_rt_umgebung_gemerkt = NULL;
    }
    __atomic_sub_fetch(&sss_fremdfäden_aktiv, 1, __ATOMIC_RELEASE);
    free(daten);
}
#endif

static void
sss_fremdfaden_schlüssel_sicherstellen(void)
{
#if defined(_WIN32) || defined(WIN32)
    if (!sss_fls_bereit)
    {
        sss_fls_slot = FlsAlloc(sss_fls_destruktor);
        sss_fls_bereit = 1;
    }
#else
    if (!sss_fremdfaden_schlüssel_bereit)
    {
        if (pthread_key_create(&sss_fremdfaden_schlüssel, sss_fremdfaden_destruktor) == 0)
        {
            sss_fremdfaden_schlüssel_bereit = 1;
        }
    }
#endif
}

static void
sss_basis_umgebung_speichern(const void* quelle)
{
    uint64_t gr = sss_umgebung_größe > 0 ? sss_umgebung_größe : 64ULL;
    if (sss_basis_umgebung == NULL)
    {
        sss_basis_umgebung = (uint8_t*)calloc(1, (size_t)gr);
        if (sss_basis_umgebung == NULL)
        {
            sss_rt_panik_grund(4);
        }
    }
    if (quelle != NULL)
    {
        memcpy(sss_basis_umgebung, quelle, (size_t)gr);
    }
    uint32_t null_index = 0;
    memcpy(sss_basis_umgebung, &null_index, sizeof(null_index));
}

static uint32_t
sss_faden_index_ziehen(void)
{
    SSS_FADEN_SPERREN();
    uint32_t index = sss_nächster_faden_index++;
    SSS_FADEN_ENTSPERREN();
    return index;
}

static void
sss_fremdfaden_arena_anlegen(uint32_t faden_index, const void* basis)
{
    uint64_t kap = SSS_RT_ARENA_GRÖSSE;
    uint8_t* arena = (uint8_t*)calloc(1, (size_t)kap);
    if (arena == NULL)
    {
        sss_rt_panik_grund(4);
    }
    uint64_t umg_gr = sss_umgebung_größe > 0 ? sss_umgebung_größe : 64ULL;
    uint64_t umg_adr = sss_rt_ausrichten(16ULL, 8ULL);
    if (umg_adr + umg_gr > kap)
    {
        free(arena);
        sss_rt_panik_grund(4);
    }
    uint8_t* umg = arena + umg_adr;
    if (basis != NULL)
    {
        memcpy(umg, basis, (size_t)umg_gr);
    }
    memcpy(umg, &faden_index, sizeof(faden_index));

    sss_rt_arena = arena;
    sss_rt_arena_kap = kap;
    sss_rt_arena_zugesagt = kap;
    sss_rt_sp = sss_rt_ausrichten(umg_adr + umg_gr, 16ULL);
    sss_rt_umgebung = umg;
    sss_rt_umgebung_gemerkt = NULL;
    memset(sss_rt_ergebnisse, 0, sizeof(sss_rt_ergebnisse));
    sss_eigene_kennung = 0;
#if defined(_WIN32) || defined(WIN32)
    sss_rt_fremdfaden_besitzt = 1;
    InterlockedIncrement64(&sss_fremdfäden_aktiv);
#else
    __atomic_add_fetch(&sss_fremdfäden_aktiv, 1, __ATOMIC_RELEASE);
#endif
}

static void
sss_fremdfaden_hook_registrieren(void)
{
#if defined(_WIN32) || defined(WIN32)
    if (sss_fls_slot != FLS_OUT_OF_INDEXES)
    {
        FlsSetValue(sss_fls_slot, sss_rt_arena);
    }
#else
    if (sss_fremdfaden_schlüssel_bereit)
    {
        pthread_setspecific(sss_fremdfaden_schlüssel, sss_rt_arena);
    }
#endif
}

// Stellt sicher, dass das Modul genau einmal initialisiert wurde (unter Sperre) und der aktuelle
// Faden eine eigene Arena samt Kopie der Basis-Umgebung besitzt. Gibt die umgebung für R15 zurück.
void*
sss_rt_export_betreten(const sss_rt_modul_t* modul)
{
    if (sss_rt_arena != NULL)
    {
        sss_faser_am_faden(1); // wie in sss_rt_callback_betreten
        sss_faser_nicht_in_c();
        return sss_rt_umgebung;
    }

    SSS_EXPORT_SPERREN();
    if (!sss_modul_initialisiert)
    {
        if (modul == NULL)
        {
            SSS_EXPORT_ENTSPERREN();
            sss_faden_panik("Export ohne Modulbeschreibung aufgerufen");
        }
        sss_rt_texte_daten = modul->texte_daten;
        sss_rt_texte_längen = modul->texte_längen;
        sss_rt_texte_anzahl = modul->texte_anzahl;
        sss_umgebung_größe = modul->umgebung_größe > 0 ? (uint64_t)modul->umgebung_größe : 64ULL;
        sss_fremdfaden_schlüssel_sicherstellen();

        sss_fremdfaden_arena_anlegen(0, NULL);
        if (modul->init_routine != NULL)
        {
            modul->init_routine(sss_rt_umgebung);
        }
        sss_basis_umgebung_speichern(sss_rt_umgebung);
        sss_modul_initialisiert = 1;
        SSS_EXPORT_ENTSPERREN();
        sss_fremdfaden_hook_registrieren();
        return sss_rt_umgebung;
    }
    SSS_EXPORT_ENTSPERREN();

    uint32_t index = sss_faden_index_ziehen();
    sss_fremdfaden_arena_anlegen(index, sss_basis_umgebung);
    sss_fremdfaden_hook_registrieren();
    return sss_rt_umgebung;
}

// Nach __init in `sss_einstieg`: Basis-Umgebung sichern, damit fremde Fäden nicht erneut __init rufen
void
sss_rt_modul_bereit(void)
{
    SSS_EXPORT_SPERREN();
    if (!sss_modul_initialisiert)
    {
        sss_fremdfaden_schlüssel_sicherstellen();
        if (sss_rt_umgebung != NULL)
        {
            sss_basis_umgebung_speichern(sss_rt_umgebung);
        }
        sss_modul_initialisiert = 1;
    }
    SSS_EXPORT_ENTSPERREN();
}

int64_t
sss_rt_fremdfäden_aktiv(void)
{
#if defined(_WIN32) || defined(WIN32)
    return (int64_t)InterlockedCompareExchange64(&sss_fremdfäden_aktiv, 0, 0);
#else
    return __atomic_load_n(&sss_fremdfäden_aktiv, __ATOMIC_ACQUIRE);
#endif
}

#if (defined(_WIN32) || defined(WIN32)) && defined(SSS_RT_BIBLIOTHEK) && !defined(SSS_RT_OHNE_DLLMAIN)
BOOL WINAPI
DllMain(HINSTANCE instanz, DWORD grund, LPVOID reserviert)
{
    (void)instanz;
    if (grund == DLL_THREAD_DETACH)
    {
        if (sss_rt_fremdfaden_besitzt)
        {
            uint8_t* arena = sss_rt_arena;
            sss_rt_arena = NULL;
            sss_rt_arena_kap = 0;
            sss_rt_arena_zugesagt = 0;
            sss_rt_sp = 0;
            sss_rt_umgebung = NULL;
            sss_rt_umgebung_gemerkt = NULL;
            sss_rt_fremdfaden_besitzt = 0;
            if (sss_fls_slot != FLS_OUT_OF_INDEXES)
            {
                FlsSetValue(sss_fls_slot, NULL);
            }
            InterlockedDecrement64(&sss_fremdfäden_aktiv);
            free(arena);
        }
    }
    else if (grund == DLL_PROCESS_DETACH && reserviert == NULL)
    {
        if (sss_fls_slot != FLS_OUT_OF_INDEXES)
        {
            DWORD slot = sss_fls_slot;
            sss_fls_slot = FLS_OUT_OF_INDEXES;
            FlsFree(slot);
        }
        free(sss_basis_umgebung);
        sss_basis_umgebung = NULL;
    }
    return TRUE;
}
#endif
// }}}

#if !defined(SSS_RT_BIBLIOTHEK)
// Lokale Verbunde liegen auf dem Systemstapel statt in der Arena. Unter Windows reserviert der Verknüpfer mehr
// (x64_verknüpfen_kern); Linux lässt den Stapel des Hauptfadens bis zur weichen Grenze wachsen, auch zur Laufzeit
static void
sss_stapel_erweitern(void)
{
#if defined(__linux__)
    struct rlimit grenze;
    if (getrlimit(RLIMIT_STACK, &grenze) == 0 && grenze.rlim_cur != RLIM_INFINITY)
    {
        rlim_t neu = grenze.rlim_cur + 16 * 1024 * 1024;
        grenze.rlim_cur = grenze.rlim_max != RLIM_INFINITY && neu > grenze.rlim_max ? grenze.rlim_max : neu;
        setrlimit(RLIMIT_STACK, &grenze);
    }
#endif
}

int
main(int argc, char** argv)
{
    (void)argc;
    (void)argv;
    sss_stapel_erweitern();
    int64_t erg = sss_einstieg();
    sss_faden_abschluss(erg);
    fflush(stdout);
    if (sss_rt_arena != NULL)
    {
        free(sss_rt_arena);
        sss_rt_arena = NULL;
    }
    if (sss_basis_umgebung != NULL)
    {
        free(sss_basis_umgebung);
        sss_basis_umgebung = NULL;
    }
    return (int)erg;
}
#endif

#ifndef SSS_RT_EINGEBETTET // sonst steht sie schon dahinter
#include "sss_faser.h"
#endif
