// Fremde Aufrufe der VM im WebAssembly-Modul (k/ffi.md 5.8): Bibliotheken lassen sich dort nicht laden und
// Maschinencode nicht ausführen. Es gibt genau zwei Bibliotheken: von »c« die Routinen der Tabelle unten, und
// »erkunder«, deren Routinen der Wirt des Moduls stellt (q/web/playground/fenster_wirt.js).
#include "spf/vm_fremd.h"

#include "bis/bs.h"
#include "bis/segment_feld.h"

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

// Kennt der Wirt die Routine `name` der Bibliothek »erkunder«?
__attribute__((import_module("sss_erkunder"), import_name("kennt"))) extern g32
web_wirt_kennt(const char* name, g32 größe);
// Ruft sie; 0: `ergebnis` steht fest, 1: das Programm anhalten, der Wirt setzt es mit dem Ergebnis fort
__attribute__((import_module("sss_erkunder"), import_name("rufe"))) extern g32
web_wirt_rufe(const char* name, g32 größe, const n64* argumente, g32 anzahl, n64* ergebnis);

// Fehlerkennungen von Linux, denn die Standardbibliothek liest hier die von glibc
#define WEB_ENOENT       2
#define WEB_EIO          5
#define WEB_EBADF        9
#define WEB_ENOMEM       12
#define WEB_EEXIST       17
#define WEB_ENOTDIR      20
#define WEB_EISDIR       21
#define WEB_EINVAL       22
#define WEB_EMFILE       24
#define WEB_EFBIG        27
#define WEB_ENOSPC       28
#define WEB_ESPIPE       29
#define WEB_ENAMETOOLONG 36
#define WEB_ENOSYS       38
#define WEB_ENOTEMPTY    39

// Das errno der Programme (»__errno_location«); es gibt nur einen Faden
static g32 web_fehlerkennung = 0;

typedef struct web_symbol_t
{
    BIS_text_t name;
    // Füllt `erg` und liefert, ob das Programm anhalten soll; NULL: der Wirt führt die Routine aus
    w32 (*fn)(const n64* a, n64* erg);
} web_symbol_t;

struct SPF_fremd_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(web_symbol_t*) vom_wirt;
};

static void*
web_zeiger(n64 wert)
{
    return (void*)(uintptr_t)wert;
}

static w32
web_scheitern(n64* erg, g32 kennung)
{
    web_fehlerkennung = kennung;
    *erg = (n64)(g64)-1;
    return false;
}

// --- Dateien ---

#include "spf/vm_dateien_web.c"

// --- Halde und Seiten ---

static w32
web_malloc(const n64* a, n64* erg)
{
    *erg = a[0] <= SIZE_MAX ? (n64)(uintptr_t)malloc((size_t)a[0]) : 0;
    return false;
}

static w32
web_calloc(const n64* a, n64* erg)
{
    *erg = a[0] <= SIZE_MAX && a[1] <= SIZE_MAX ? (n64)(uintptr_t)calloc((size_t)a[0], (size_t)a[1]) : 0;
    return false;
}

static w32
web_realloc(const n64* a, n64* erg)
{
    *erg = a[1] <= SIZE_MAX ? (n64)(uintptr_t)realloc(web_zeiger(a[0]), (size_t)a[1]) : 0;
    return false;
}

static w32
web_free(const n64* a, n64* erg)
{
    (void)erg;
    free(web_zeiger(a[0]));
    return false;
}

// Nur anonyme Seiten; `munmap` gibt immer die ganze Abbildung zurück
static w32
web_mmap(const n64* a, n64* erg)
{
    n64 größe = (a[1] + 4095) & ~(n64)4095;
    if ((g32)a[4] != -1 || größe == 0 || größe > SIZE_MAX - 4096)
    {
        return web_scheitern(erg, WEB_EINVAL);
    }
    void* seiten = aligned_alloc(4096, (size_t)größe);
    if (seiten == NULL)
    {
        return web_scheitern(erg, WEB_ENOMEM);
    }
    memset(seiten, 0, (size_t)größe);
    *erg = (n64)(uintptr_t)seiten;
    return false;
}

static w32
web_munmap(const n64* a, n64* erg)
{
    free(web_zeiger(a[0]));
    *erg = 0;
    return false;
}

static w32
web_msync(const n64* a, n64* erg)
{
    if ((a[0] & 4095) != 0)
    {
        return web_scheitern(erg, WEB_EINVAL);
    }
    *erg = 0;
    return false;
}

// --- Zeit ---

// Schreibt struct timespec wie auf x86-64: zwei g64
static w32
web_clock_gettime(const n64* a, n64* erg)
{
    struct timespec t;
    if (clock_gettime((g32)a[0] == 0 ? CLOCK_REALTIME : CLOCK_MONOTONIC, &t) != 0)
    {
        return web_scheitern(erg, WEB_EINVAL);
    }
    g64 werte[2] = { (g64)t.tv_sec, (g64)t.tv_nsec };
    memcpy(web_zeiger(a[1]), werte, sizeof(werte));
    *erg = 0;
    return false;
}

static w32
web_usleep(const n64* a, n64* erg)
{
    n64 nanos = (n64)(n32)a[0] * 1000;
    *erg = 0;
    return web_wirt_rufe("schlafen", 8, &nanos, 1, erg) != 0;
}

// --- Standardströme und Prozess ---

static w32
web_read(const n64* a, n64* erg)
{
    datei_web_offen_t* datei = datei_web_offen(a[0]);
    if (datei != NULL)
    {
        return datei_web_read(datei, a, erg);
    }
    ssize_t n = read((g32)a[0], web_zeiger(a[1]), a[2] <= INT32_MAX ? (size_t)a[2] : INT32_MAX);
    if (n < 0)
    {
        return web_scheitern(erg, WEB_EIO);
    }
    *erg = (n64)n;
    return false;
}

static w32
web_write(const n64* a, n64* erg)
{
    datei_web_offen_t* datei = datei_web_offen(a[0]);
    if (datei != NULL)
    {
        return datei_web_write(datei, a, erg);
    }
    ssize_t n = write((g32)a[0], web_zeiger(a[1]), a[2] <= INT32_MAX ? (size_t)a[2] : INT32_MAX);
    if (n < 0)
    {
        return web_scheitern(erg, WEB_EIO);
    }
    *erg = (n64)n;
    return false;
}

static w32
web_fflush(const n64* a, n64* erg)
{
    (void)a; // C-Ströme haben hier nur der Ersteller selbst
    *erg = (n64)(g64)fflush(NULL);
    return false;
}

static w32
web_exit(const n64* a, n64* erg)
{
    (void)erg;
    exit((g32)a[0]);
}

static w32
web_errno_location(const n64* a, n64* erg)
{
    (void)a;
    *erg = (n64)(uintptr_t)&web_fehlerkennung;
    return false;
}

static w32
web_sysconf(const n64* a, n64* erg)
{
    if ((g32)a[0] != 84) // _SC_NPROCESSORS_ONLN
    {
        return web_scheitern(erg, WEB_EINVAL);
    }
    *erg = 1;
    return false;
}

static w32
web_getcwd(const n64* a, n64* erg)
{
    *erg = 0;
    if (a[1] < 2)
    {
        web_fehlerkennung = WEB_EINVAL;
        return false;
    }
    memcpy(web_zeiger(a[0]), "/", 2);
    *erg = a[0];
    return false;
}

// --- Was es im Erkunder nicht gibt: Umgebungsvariablen, Prozesse ---

static w32
web_fehlt(const n64* a, n64* erg)
{
    (void)a;
    return web_scheitern(erg, WEB_ENOSYS);
}

static w32
web_fehlt_null(const n64* a, n64* erg)
{
    (void)a;
    web_fehlerkennung = WEB_ENOENT;
    *erg = 0;
    return false;
}

static w32
web_fehlt_kennung(const n64* a, n64* erg)
{
    (void)a;
    *erg = WEB_ENOSYS; // posix_spawnp liefert die Kennung selbst
    return false;
}

#define WEB_SYMBOL(NAME, FN) { { .größe = sizeof(NAME) - 1, .länge = sizeof(NAME) - 1, .daten = NAME }, FN }
static web_symbol_t web_c[] = {
    WEB_SYMBOL("malloc", web_malloc),
    WEB_SYMBOL("free", web_free),
    WEB_SYMBOL("realloc", web_realloc),
    WEB_SYMBOL("calloc", web_calloc),
    WEB_SYMBOL("clock_gettime", web_clock_gettime),
    WEB_SYMBOL("mmap", web_mmap),
    WEB_SYMBOL("munmap", web_munmap),
    WEB_SYMBOL("msync", web_msync),
    WEB_SYMBOL("usleep", web_usleep),
    WEB_SYMBOL("read", web_read),
    WEB_SYMBOL("write", web_write),
    WEB_SYMBOL("fflush", web_fflush),
    WEB_SYMBOL("exit", web_exit),
    WEB_SYMBOL("__errno_location", web_errno_location),
    WEB_SYMBOL("sysconf", web_sysconf),
    WEB_SYMBOL("getcwd", web_getcwd),
    WEB_SYMBOL("getenv", web_fehlt_null),
    WEB_SYMBOL("open", datei_web_open),
    WEB_SYMBOL("close", datei_web_close),
    WEB_SYMBOL("lseek", datei_web_lseek),
    WEB_SYMBOL("stat", datei_web_stat),
    WEB_SYMBOL("unlink", datei_web_unlink),
    WEB_SYMBOL("rename", datei_web_rename),
    WEB_SYMBOL("mkdir", datei_web_mkdir),
    WEB_SYMBOL("rmdir", datei_web_rmdir),
    WEB_SYMBOL("opendir", datei_web_opendir),
    WEB_SYMBOL("readdir", datei_web_readdir),
    WEB_SYMBOL("closedir", datei_web_closedir),
    WEB_SYMBOL("waitpid", web_fehlt),
    WEB_SYMBOL("posix_spawnp", web_fehlt_kennung),
};
#undef WEB_SYMBOL
#define WEB_C_ANZAHL ((g32)(sizeof(web_c) / sizeof(web_c[0])))

static web_symbol_t*
web_c_suchen(BIS_text_t name)
{
    for (g32 i = 0; i < WEB_C_ANZAHL; ++i)
    {
        if (bis_text_ist_gleich(web_c[i].name, name))
        {
            return &web_c[i];
        }
    }
    return NULL;
}

w32
spf_fremd_vorhanden(const SPF_ir_bibliothek_t* bibliothek, BIS_text_t symbol)
{
    if (bibliothek == NULL)
    {
        return false; // Aufruf über einen C-Funktionszeiger
    }
    if (bis_text_ist_gleich(bibliothek->name, bis_text("c")))
    {
        return web_c_suchen(symbol) != NULL;
    }
    return bis_text_ist_gleich(bibliothek->name, bis_text("erkunder")) &&
        web_wirt_kennt(symbol.daten, (g32)symbol.größe) != 0;
}

SPF_fremd_t*
spf_fremd_erstellen(BIS_speicher_t* speicher)
{
    SPF_fremd_t* erg = speicher->Anfordern(speicher, (g64)sizeof(SPF_fremd_t));
    memset(erg, 0, sizeof(SPF_fremd_t));
    erg->speicher = speicher;
    bis_sf_init(&erg->vom_wirt);
    return erg;
}

void
spf_fremd_freigeben(SPF_fremd_t* fremd)
{
    if (fremd != NULL)
    {
        bis_sf_leeren(&fremd->vom_wirt);
    }
}

void
spf_fremd_vorbereiten(SPF_fremd_t* fremd)
{
    (void)fremd;
}

void
spf_fremd_behalten(SPF_fremd_t* fremd)
{
    (void)fremd;
}

void*
spf_fremd_symbol(
    SPF_fremd_t* fremd,
    const SPF_ir_bibliothek_t* bibliothek,
    BIS_text_t symbol,
    BIS_text_t* fehler)
{
    if (bis_text_ist_gleich(bibliothek->name, bis_text("c")))
    {
        web_symbol_t* s = web_c_suchen(symbol);
        if (s != NULL)
        {
            return s;
        }
    }
    else if (bis_text_ist_gleich(bibliothek->name, bis_text("erkunder")))
    {
        for (n64 i = 0; i < bis_sf_anzahl(&fremd->vom_wirt); ++i)
        {
            web_symbol_t* s = bis_sf_wert(&fremd->vom_wirt, i);
            if (bis_text_ist_gleich(s->name, symbol))
            {
                return s;
            }
        }
        if (spf_fremd_vorhanden(bibliothek, symbol))
        {
            web_symbol_t* neu = fremd->speicher->Anfordern(fremd->speicher, (g64)sizeof(web_symbol_t));
            *neu = (web_symbol_t){ .name = symbol, .fn = NULL };
            bis_sf_hinzufügen(fremd->speicher, &fremd->vom_wirt, neu);
            return neu;
        }
    }
    char puffer[512];
    snprintf(puffer, sizeof(puffer),
        "VM: Die fremde Routine »%.*s« aus »%.*s« gibt es auf dieser Plattform (WebAssembly) nicht.",
        (int)symbol.größe, symbol.daten, (int)bibliothek->name.größe, bibliothek->name.daten);
    size_t länge = strlen(puffer);
    char* kopie = fremd->speicher->Anfordern(fremd->speicher, (g64)länge + 1);
    memcpy(kopie, puffer, länge + 1);
    *fehler = bis_text(kopie);
    return NULL;
}

w32
spf_fremd_aufrufen(
    SPF_fremd_t* fremd,
    void* ziel,
    const n64* argumente,
    const n8* ist_gleit,
    const n8* zwang_stapel,
    g32 anzahl,
    SPF_fremd_ergebnis_t* ergebnis,
    BIS_text_t* fehler)
{
    (void)ist_gleit;
    (void)zwang_stapel;
    // `ziel` kann aus dem Programm stammen (C-Funktionszeiger)
    web_symbol_t* symbol = NULL;
    for (g32 i = 0; i < WEB_C_ANZAHL && symbol == NULL; ++i)
    {
        symbol = ziel == &web_c[i] ? &web_c[i] : NULL;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&fremd->vom_wirt) && symbol == NULL; ++i)
    {
        symbol = ziel == bis_sf_wert(&fremd->vom_wirt, i) ? ziel : NULL;
    }
    if (symbol == NULL)
    {
        *fehler = bis_text("VM: Aufrufe über fremde Funktionszeiger gibt es auf dieser Plattform (WebAssembly) nicht");
        return false;
    }
    if (symbol->fn == NULL)
    {
        ergebnis->anhalten = web_wirt_rufe(
            symbol->name.daten, (g32)symbol->name.größe, argumente, anzahl, &ergebnis->ganz) != 0;
        return true;
    }
    // Die Tabelle liest höchstens sechs Argumente; ein Programm darf eine Routine mit weniger deklarieren
    n64 werte[6] = {0};
    memcpy(werte, argumente, (size_t)(anzahl < 6 ? anzahl : 6) * sizeof(n64));
    ergebnis->anhalten = symbol->fn(werte, &ergebnis->ganz);
    return true;
}

void*
spf_fremd_rückruf_einstieg(
    SPF_fremd_t* fremd, SPF_fremd_rückruf_fn fn, void* prog, g32 routine_id, BIS_text_t* fehler)
{
    (void)fremd;
    (void)fn;
    (void)prog;
    (void)routine_id;
    *fehler = bis_text("VM: Callbacks aus fremdem Code gibt es auf dieser Plattform (WebAssembly) nicht");
    return NULL;
}
