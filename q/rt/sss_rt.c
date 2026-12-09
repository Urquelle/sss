/* SSS C-Laufzeitbibliothek (sss_rt) für das native x86-64-Backend.
 * Selbstständig (nur ISO-C17-Standardbibliothek + Win32 UTF-8-Konsole). */
#if !defined(_WIN32) && !defined(WIN32)
#define _DEFAULT_SOURCE // pthread und flockfile bei -std=c17
#endif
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
// hier liegt nur die beim Start angelegte. Neue Fäden richtet der Abschnitt »Fäden« unten ein.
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
        exit(1);
    }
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
    // Text und Zeilenende bleiben auch bei mehreren Fäden zusammen
#if defined(_WIN32) || defined(WIN32)
    _lock_file(stdout);
#else
    flockfile(stdout);
#endif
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
#if defined(_WIN32) || defined(WIN32)
    _unlock_file(stdout);
#else
    funlockfile(stdout);
#endif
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


// Fäden {{{
// Die Liste der Fäden führt die Laufzeit selbst: so fällt doppeltes oder vergessenes Warten auf.
#if defined(_WIN32) || defined(WIN32)
#include <process.h>
typedef uintptr_t sss_faden_griff_t;
static SRWLOCK sss_faden_sperre = SRWLOCK_INIT;
#define SSS_FADEN_SPERREN()    AcquireSRWLockExclusive(&sss_faden_sperre)
#define SSS_FADEN_ENTSPERREN() ReleaseSRWLockExclusive(&sss_faden_sperre)
#else
#include <pthread.h>
typedef pthread_t sss_faden_griff_t;
static pthread_mutex_t sss_faden_sperre = PTHREAD_MUTEX_INITIALIZER;
#define SSS_FADEN_SPERREN()    pthread_mutex_lock(&sss_faden_sperre)
#define SSS_FADEN_ENTSPERREN() pthread_mutex_unlock(&sss_faden_sperre)
#endif

// Vom Ersteller erzeugt: setzt R15 auf die umgebung und ruft die SSS-Routine
extern void sss_faden_schale(void* routine, void* daten, void* umgebung);

enum { SSS_FADEN_OFFEN = 1, SSS_FADEN_WIRD_ERWARTET, SSS_FADEN_BEENDET };

typedef struct sss_faden_t
{
    void* routine;
    void* daten;
    uint8_t* umgebung;
    uint8_t* stapel;
    uint64_t stapel_größe;
    int64_t kennung;
    int zustand;
    sss_faden_griff_t griff;
} sss_faden_t;

static sss_faden_t** sss_fäden = NULL;
static int64_t sss_fäden_anzahl = 0;
static int64_t sss_fäden_platz = 0;
static _Thread_local int64_t sss_eigene_kennung = 0; // Hauptfaden: 0
static uint64_t sss_umgebung_größe = 64;
static int64_t sss_temp_versatz = -1; // Platz von temp_speicherwirt in der umgebung

static void
sss_faden_panik(const char* meldung)
{
    fprintf(stderr, "Laufzeitfehler: %s\n", meldung);
    fflush(stderr);
    exit(1);
}

void
sss_rt_faden_vorbereiten(int64_t umgebung_größe, int64_t temp_versatz)
{
    sss_umgebung_größe = umgebung_größe > 0 ? (uint64_t)umgebung_größe : 64;
    sss_temp_versatz = temp_versatz;
}

static void
sss_faden_laufen(sss_faden_t* faden)
{
    sss_eigene_kennung = faden->kennung;
    sss_rt_arena = faden->stapel;
    sss_rt_arena_kap = faden->stapel_größe;
    sss_rt_sp = 16;
    sss_rt_umgebung = faden->umgebung;
    sss_faden_schale(faden->routine, faden->daten, faden->umgebung);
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

// Der Systemstapel nimmt Registerablagen und C-Aufrufe auf und braucht eine Untergrenze
static int
sss_faden_erzeugen(sss_faden_t* faden, uint64_t größe)
{
    uint64_t system = größe < 256 * 1024 ? 256 * 1024 : größe;
#if defined(_WIN32) || defined(WIN32)
    if (system > 0x7FFFFFFFu) return 0;
    faden->griff = _beginthreadex(NULL, (unsigned)system, sss_faden_einstieg, faden,
        STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
    return faden->griff != 0;
#else
    pthread_attr_t merkmale;
    if (pthread_attr_init(&merkmale) != 0) return 0;
    int gut = pthread_attr_setstacksize(&merkmale, (size_t)system) == 0 &&
        pthread_create(&faden->griff, &merkmale, sss_faden_einstieg, faden) == 0;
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
    faden->stapel = größe <= (uint64_t)INT32_MAX ? (uint8_t*)calloc(1, (size_t)größe) : NULL;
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
        // Kopie der umgebung vom Startzeitpunkt: eigener thread_index, kein temp_speicherwirt
        memcpy(faden->umgebung, umgebung, (size_t)sss_umgebung_größe);
        faden->kennung = sss_fäden_anzahl + 1;
        uint32_t index = (uint32_t)faden->kennung;
        memcpy(faden->umgebung, &index, sizeof(index));
        if (sss_temp_versatz >= 0) memset(faden->umgebung + sss_temp_versatz, 0, 16);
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
        free(faden->stapel);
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
    if (zustand != SSS_FADEN_OFFEN) sss_faden_panik("Auf diesen Faden wurde schon gewartet");

#if defined(_WIN32) || defined(WIN32)
    WaitForSingleObject((HANDLE)faden->griff, INFINITE);
    CloseHandle((HANDLE)faden->griff);
#else
    pthread_join(faden->griff, NULL);
#endif

    SSS_FADEN_SPERREN();
    faden->zustand = SSS_FADEN_BEENDET;
    free(faden->stapel);
    free(faden->umgebung);
    faden->stapel = NULL;
    faden->umgebung = NULL;
    SSS_FADEN_ENTSPERREN();
}

// Beim Ende von `Ausführen`: auf jeden Faden muss gewartet worden sein
static void
sss_faden_abschluss(void)
{
    SSS_FADEN_SPERREN();
    int offen = 0;
    for (int64_t i = 0; i < sss_fäden_anzahl; ++i)
    {
        offen = offen || sss_fäden[i]->zustand != SSS_FADEN_BEENDET;
    }
    SSS_FADEN_ENTSPERREN();
    if (offen)
    {
        fflush(stdout);
        sss_faden_panik("Das Programm endet, ohne auf alle Fäden gewartet zu haben");
    }
    for (int64_t i = 0; i < sss_fäden_anzahl; ++i)
    {
        free(sss_fäden[i]);
    }
    free(sss_fäden);
}
// }}}

int
main(int argc, char** argv)
{
    (void)argc;
    (void)argv;
    int64_t erg = sss_einstieg();
    sss_faden_abschluss();
    fflush(stdout);
    if (sss_rt_arena != NULL)
    {
        free(sss_rt_arena);
        sss_rt_arena = NULL;
    }
    return (int)erg;
}
