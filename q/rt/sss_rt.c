/* SSS C-Laufzeitbibliothek (sss_rt) für das native x86-64-Backend.
 * Selbstständig (nur ISO-C17-Standardbibliothek + Win32 UTF-8-Konsole). */
#include "sss_128.h"
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32) || defined(WIN32)
#include <windows.h>
#endif

#define SSS_RT_ARENA_GRÖSSE (16ULL * 1024ULL * 1024ULL)

// Je Faden getrennt. Die laufende umgebung selbst steht im Register R15 des erzeugten Codes;
// hier liegt nur die beim Start angelegte. Zustand für neue Fäden anlegen: noch offen (sss-e92).
static _Thread_local uint8_t*  sss_rt_arena = NULL;
static _Thread_local uint64_t  sss_rt_arena_kap = 0;
static _Thread_local uint64_t  sss_rt_sp = 0;
static _Thread_local void*     sss_rt_umgebung = NULL;
static _Thread_local int64_t   sss_rt_ergebnisse[32]; // 16..31: obere Hälften von 128-Bit-Werten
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
    fprintf(stderr, "%s\n", meldung);
    fflush(stderr);
    exit(1);
}

void
sss_rt_panik(int64_t text_id)
{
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
    exit(1);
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

void*
sss_rt_alloka(int64_t größe)
{
    uint64_t gr = größe > 0 ? (uint64_t)größe : 8ULL;
    uint64_t adr = sss_rt_ausrichten(sss_rt_sp, 8);
    if (sss_rt_arena == NULL || adr + gr > sss_rt_arena_kap)
    {
        sss_rt_panik_grund(4);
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

void
sss_rt_ausgabe_ganz(int64_t wert)
{
    printf("%lld\n", (long long)wert);
}

void
sss_rt_ausgabe_nat(uint64_t wert)
{
    printf("%llu\n", (unsigned long long)wert);
}

void
sss_rt_ausgabe_dezimal(double wert)
{
    printf("%g\n", wert);
}

void
sss_rt_roh_ausgabe(const uint8_t* sicht)
{
    const uint8_t* daten = NULL;
    uint64_t länge = 0;
    if (sicht != NULL)
    {
        memcpy(&daten, sicht, 8);
        memcpy(&länge, sicht + 8, 8);
    }
    if (länge > 0 && daten != NULL)
    {
        fwrite(daten, 1, (size_t)länge, stdout);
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
sss_rt_ausgabe_128(const sss_u128* a, int64_t vorzeichen)
{
    char text[48];
    sss_128_text(text, *a, (int)vorzeichen);
    puts(text);
}

void
sss_rt_ausgabe_bool(int64_t wert)
{
    fputs(wert != 0 ? "wahr\n" : "unwahr\n", stdout);
}

void
sss_rt_ausgabe_text(int64_t text_id)
{
    if (text_id >= 0 && text_id < sss_rt_texte_anzahl &&
        sss_rt_texte_daten != NULL && sss_rt_texte_längen != NULL)
    {
        int64_t len = sss_rt_texte_längen[text_id];
        if (len > 0 && sss_rt_texte_daten[text_id] != NULL)
        {
            fwrite(sss_rt_texte_daten[text_id], 1, (size_t)len, stdout);
        }
    }
    fputc('\n', stdout);
}

int64_t
sss_rt_text_gleich(int64_t a_id, int64_t b_id)
{
    if (a_id == b_id)
    {
        return 1;
    }
    if (a_id < 0 || b_id < 0 ||
        a_id >= sss_rt_texte_anzahl || b_id >= sss_rt_texte_anzahl ||
        sss_rt_texte_daten == NULL || sss_rt_texte_längen == NULL)
    {
        return 0;
    }
    int64_t la = sss_rt_texte_längen[a_id];
    int64_t lb = sss_rt_texte_längen[b_id];
    if (la != lb)
    {
        return 0;
    }
    if (la <= 0)
    {
        return 1;
    }
    return memcmp(sss_rt_texte_daten[a_id], sss_rt_texte_daten[b_id], (size_t)la) == 0 ? 1 : 0;
}

extern int64_t sss_einstieg(void);

// Länge eines Textes in Bytes
int64_t
sss_rt_text_länge(int64_t id)
{
    return (id >= 0 && id < sss_rt_texte_anzahl && sss_rt_texte_längen != NULL) ? sss_rt_texte_längen[id] : 0;
}

// Zeiger auf die UTF-8-Bytes eines Textes
const char*
sss_rt_text_daten(int64_t id)
{
    return (id >= 0 && id < sss_rt_texte_anzahl && sss_rt_texte_daten != NULL && sss_rt_texte_daten[id] != NULL)
        ? sss_rt_texte_daten[id]
        : "";
}


int
main(int argc, char** argv)
{
    (void)argc;
    (void)argv;
    int64_t erg = sss_einstieg();
    fflush(stdout);
    if (sss_rt_arena != NULL)
    {
        free(sss_rt_arena);
        sss_rt_arena = NULL;
    }
    return (int)erg;
}
