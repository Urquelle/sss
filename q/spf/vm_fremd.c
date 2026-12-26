// Fremde Aufrufe in der VM: Bibliotheken laden und über ein allgemeines Trampolin je ABI rufen.
// Das Trampolin lädt nur vorbereitete Registerbilder und Stapelplätze; die Zuordnung geschieht in C.
#include "spf/vm_fremd.h"

#include "bis/bs.h"
#include "bis/segment_feld.h"
#include "spf/x64_kodierer.h"

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define SPF_FREMD_MAX_KENNUNGEN 2

typedef struct SPF_fremd_rahmen_t
{
    void* ziel;
    n64 ganz[6];
    n64 gleit[8];
    n64 stapel[SPF_FREMD_MAX_STAPEL];
    n64 stapel_anzahl;
    n64 bereich; // Bytes auf dem Stapel, Vielfaches von 16
    n64 gleit_anzahl; // SysV: Zahl der benutzten XMM-Register, für `AL` bei C-variadischen Aufrufen
    n64 erg_ganz;
    n64 erg_gleit;
    n64 erg_ganz2; // RDX
    n64 erg_gleit2; // XMM1
} SPF_fremd_rahmen_t;

typedef void (*SPF_fremd_trampolin_fn)(SPF_fremd_rahmen_t*);

typedef struct SPF_fremd_bibliothek_t
{
    BIS_text_t name;
    BIS_text_t quelldatei;
    void* kennungen[SPF_FREMD_MAX_KENNUNGEN]; // »c« besteht unter Linux aus libc und libm
} SPF_fremd_bibliothek_t;

struct SPF_fremd_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(SPF_fremd_bibliothek_t) bibliotheken;
    void* code;
    g64 code_größe;
    // fflush der geladenen C-Laufzeit: ihre Puffer sind nicht die des Erstellers
    int (*c_leeren)(void*);
    void* rückruf_eintritt; // gemeinsamer Einstieg für Callbacks
    g64 rückruf_eintritt_größe;
    BIS_SegmentFeld(void*) rückruf_ziele;
    w32 behalten; // ein aufgegebener Faden läuft noch: nicht freigeben
};

static BIS_text_t
fremd_kopie(SPF_fremd_t* fremd, BIS_text_t text)
{
    char* kopie = fremd->speicher->Anfordern(fremd->speicher, (g64)text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(kopie, text.daten, (size_t)text.größe);
    }
    kopie[text.größe] = '\0';
    return bis_text(kopie);
}

static BIS_text_t
fremd_meldung(SPF_fremd_t* fremd, const char* muster, BIS_text_t a, BIS_text_t b)
{
    char puffer[512];
    int n = snprintf(puffer, sizeof(puffer), muster, (int)a.größe, a.daten, (int)b.größe, b.daten);
    n64 länge = n < 0 ? 0 : (n >= (int)sizeof(puffer) ? sizeof(puffer) - 1 : (n64)n);
    char* kopie = fremd->speicher->Anfordern(fremd->speicher, (g64)länge + 1);
    memcpy(kopie, puffer, länge);
    kopie[länge] = '\0';
    return bis_text(kopie);
}

#define F_OFFSET(feld) ((g32)offsetof(SPF_fremd_rahmen_t, feld))

static w32
fremd_trampolin_bauen(SPF_fremd_t* fremd)
{
    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;
    SPF_x64_kodierer_t* k = spf_x64_kodierer_erstellen(fremd->speicher);
    spf_x64_kodierer_init(fremd->speicher, k);
    spf_x64_kod_marken_zurücksetzen(k);

    spf_x64_push(k, SPF_X64_RBP);
    spf_x64_mov_rr(k, SPF_X64_RBP, SPF_X64_RSP);
    spf_x64_push(k, SPF_X64_RBX);
    spf_x64_push(k, SPF_X64_R12); // RSP ist jetzt auf 16 ausgerichtet
    spf_x64_mov_rr(k, SPF_X64_RBX, win ? SPF_X64_RCX : SPF_X64_RDI);
    spf_x64_mov_rm64(k, SPF_X64_RAX, SPF_X64_RBX, F_OFFSET(bereich));
    spf_x64_sub_rr_breite(k, 64, SPF_X64_RSP, SPF_X64_RAX);

    // Stapelargumente kopieren (Win64: hinter dem Schattenraum)
    spf_x64_lea_rm(k, SPF_X64_R10, SPF_X64_RSP, win ? 32 : 0);
    spf_x64_lea_rm(k, SPF_X64_R11, SPF_X64_RBX, F_OFFSET(stapel));
    spf_x64_mov_rm64(k, SPF_X64_R12, SPF_X64_RBX, F_OFFSET(stapel_anzahl));
    g32 schleife = spf_x64_kod_marke_neu(k);
    g32 fertig = spf_x64_kod_marke_neu(k);
    spf_x64_kod_marke_setzen(k, schleife);
    spf_x64_test_rr(k, SPF_X64_R12, SPF_X64_R12);
    spf_x64_jcc_marke(k, SPF_X64_BED_E, fertig);
    spf_x64_mov_rm64(k, SPF_X64_RAX, SPF_X64_R11, 0);
    spf_x64_mov_mr64(k, SPF_X64_R10, 0, SPF_X64_RAX);
    spf_x64_add_ri32(k, SPF_X64_R10, 8);
    spf_x64_add_ri32(k, SPF_X64_R11, 8);
    spf_x64_sub_ri32(k, SPF_X64_R12, 1);
    spf_x64_jmp_marke(k, schleife);
    spf_x64_kod_marke_setzen(k, fertig);

    static const SPF_x64_reg_e regs_win[4] = {SPF_X64_RCX, SPF_X64_RDX, SPF_X64_R8, SPF_X64_R9};
    static const SPF_x64_reg_e regs_sysv[6] = {SPF_X64_RDI, SPF_X64_RSI, SPF_X64_RDX, SPF_X64_RCX, SPF_X64_R8, SPF_X64_R9};
    for (g32 i = 0; i < (win ? 4 : 8); ++i)
    {
        spf_x64_movsd_xm(k, (SPF_x64_xmm_e)i, SPF_X64_RBX, F_OFFSET(gleit) + 8 * i);
    }
    for (g32 i = 0; i < (win ? 4 : 6); ++i)
    {
        spf_x64_mov_rm64(k, win ? regs_win[i] : regs_sysv[i], SPF_X64_RBX, F_OFFSET(ganz) + 8 * i);
    }
    // AL enthält die Zahl der Vektorregister (SysV, C-variadisch); das schadet nicht-variadischen Aufrufen nicht
    spf_x64_mov_rm64(k, SPF_X64_R11, SPF_X64_RBX, F_OFFSET(ziel));
    spf_x64_mov_rm64(k, SPF_X64_RAX, SPF_X64_RBX, F_OFFSET(gleit_anzahl));
    spf_x64_call_r64(k, SPF_X64_R11);
    spf_x64_mov_mr64(k, SPF_X64_RBX, F_OFFSET(erg_ganz), SPF_X64_RAX);
    spf_x64_movsd_mx(k, SPF_X64_RBX, F_OFFSET(erg_gleit), SPF_X64_XMM0);
    spf_x64_mov_mr64(k, SPF_X64_RBX, F_OFFSET(erg_ganz2), SPF_X64_RDX);
    spf_x64_movsd_mx(k, SPF_X64_RBX, F_OFFSET(erg_gleit2), SPF_X64_XMM1);

    spf_x64_lea_rm(k, SPF_X64_RSP, SPF_X64_RBP, -16);
    spf_x64_pop(k, SPF_X64_R12);
    spf_x64_pop(k, SPF_X64_RBX);
    spf_x64_pop(k, SPF_X64_RBP);
    spf_x64_ret(k);
    if (!spf_x64_kod_marken_auflösen(k))
    {
        return false;
    }

    g64 größe = (g64)bis_sf_anzahl(&k->bytes);
    n8* flach = fremd->speicher->Anfordern(fremd->speicher, größe);
    for (g64 i = 0; i < größe; ++i)
    {
        flach[i] = bis_sf_wert(&k->bytes, (n64)i);
    }
    fremd->code = bis_bs_code_anlegen(flach, größe);
    fremd->code_größe = größe;
    return fremd->code != NULL;
}

// --- Callbacks: C ruft SSS (k/ffi.md 5.5) ---
// Je Zielroutine ein kleiner Einstieg (lädt R10 mit dem Ziel und springt in einen gemeinsamen Einstieg). Der
// gemeinsame Einstieg legt die Argumentregister in einen Rahmen und ruft `spf_fremd_rückruf_innen`; danach
// lädt er RAX und XMM0 aus dem Rahmen.

typedef struct SPF_fremd_rückruf_ziel_t
{
    SPF_fremd_rückruf_fn fn;
    void* prog;
    g32 routine_id;
    void* stub;
} SPF_fremd_rückruf_ziel_t;

#define SPF_FREMD_STUB_GRÖSSE 32

static void
spf_fremd_rückruf_innen(SPF_fremd_rückruf_ziel_t* ziel, SPF_fremd_rückruf_args_t* args)
{
    ziel->fn(ziel->prog, ziel->routine_id, args);
}

#define R_OFFSET(feld) ((g32)offsetof(SPF_fremd_rückruf_args_t, feld))

static w32
fremd_rückruf_eintritt_bauen(SPF_fremd_t* fremd)
{
    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;
    SPF_x64_kodierer_t* k = spf_x64_kodierer_erstellen(fremd->speicher);
    spf_x64_kodierer_init(fremd->speicher, k);
    spf_x64_kod_marken_zurücksetzen(k);

    // Win64: 32 Byte Schattenraum, dann der Rahmen; die Summe hält RSP auf 16 ausgerichtet
    g32 rahmen = (32 + (g32)sizeof(SPF_fremd_rückruf_args_t) + 15) / 16 * 16;
    g32 basis = win ? 32 : 0;
    spf_x64_push(k, SPF_X64_RBP);
    spf_x64_mov_rr(k, SPF_X64_RBP, SPF_X64_RSP);
    spf_x64_sub_ri32(k, SPF_X64_RSP, rahmen);

    static const SPF_x64_reg_e regs_win[4] = {SPF_X64_RCX, SPF_X64_RDX, SPF_X64_R8, SPF_X64_R9};
    static const SPF_x64_reg_e regs_sysv[6] = {SPF_X64_RDI, SPF_X64_RSI, SPF_X64_RDX, SPF_X64_RCX, SPF_X64_R8, SPF_X64_R9};
    for (g32 i = 0; i < (win ? 4 : 6); ++i)
    {
        spf_x64_mov_mr64(k, SPF_X64_RSP, basis + R_OFFSET(ganz) + 8 * i, win ? regs_win[i] : regs_sysv[i]);
    }
    for (g32 i = 0; i < (win ? 4 : 8); ++i)
    {
        spf_x64_movsd_mx(k, SPF_X64_RSP, basis + R_OFFSET(gleit) + 8 * i, (SPF_x64_xmm_e)i);
    }

    // Über dem gesicherten RBP und der Rücksprungadresse, bei Win64 auch über dem Schattenraum des Aufrufers
    spf_x64_lea_rm(k, SPF_X64_RAX, SPF_X64_RBP, win ? 48 : 16);
    spf_x64_mov_mr64(k, SPF_X64_RSP, basis + R_OFFSET(stapel), SPF_X64_RAX);

    // innen(ziel = R10, args = RSP + basis)
    spf_x64_mov_rr(k, win ? SPF_X64_RCX : SPF_X64_RDI, SPF_X64_R10);
    spf_x64_lea_rm(k, win ? SPF_X64_RDX : SPF_X64_RSI, SPF_X64_RSP, basis);
    spf_x64_mov_ri64(k, SPF_X64_RAX, (g64)(uintptr_t)&spf_fremd_rückruf_innen);
    spf_x64_call_r64(k, SPF_X64_RAX);

    spf_x64_mov_rm64(k, SPF_X64_RAX, SPF_X64_RSP, basis + R_OFFSET(erg_ganz));
    spf_x64_movsd_xm(k, SPF_X64_XMM0, SPF_X64_RSP, basis + R_OFFSET(erg_gleit));
    spf_x64_mov_rr(k, SPF_X64_RSP, SPF_X64_RBP);
    spf_x64_pop(k, SPF_X64_RBP);
    spf_x64_ret(k);
    if (!spf_x64_kod_marken_auflösen(k))
    {
        return false;
    }

    g64 größe = (g64)bis_sf_anzahl(&k->bytes);
    n8* flach = fremd->speicher->Anfordern(fremd->speicher, größe);
    for (g64 i = 0; i < größe; ++i)
    {
        flach[i] = bis_sf_wert(&k->bytes, (n64)i);
    }
    fremd->rückruf_eintritt = bis_bs_code_anlegen(flach, größe);
    fremd->rückruf_eintritt_größe = größe;
    return fremd->rückruf_eintritt != NULL;
}

void*
spf_fremd_rückruf_einstieg(
    SPF_fremd_t* fremd, SPF_fremd_rückruf_fn fn, void* prog, g32 routine_id, BIS_text_t* fehler)
{
    for (n64 i = 0; i < bis_sf_anzahl(&fremd->rückruf_ziele); ++i)
    {
        SPF_fremd_rückruf_ziel_t* z = bis_sf_wert(&fremd->rückruf_ziele, i);
        if (z->prog == prog && z->routine_id == routine_id && z->fn == fn)
        {
            return z->stub;
        }
    }
    if (fremd->rückruf_eintritt == NULL && !fremd_rückruf_eintritt_bauen(fremd))
    {
        *fehler = bis_text("VM: Ausführbarer Speicher für Callbacks nicht verfügbar");
        return NULL;
    }

    SPF_fremd_rückruf_ziel_t* ziel = fremd->speicher->Anfordern(fremd->speicher, (g64)sizeof(SPF_fremd_rückruf_ziel_t));
    ziel->fn = fn;
    ziel->prog = prog;
    ziel->routine_id = routine_id;

    // mov r10, ziel; mov r11, eintritt; jmp r11
    n8 stub[SPF_FREMD_STUB_GRÖSSE] = {0};
    g32 p = 0;
    g64 wert = (g64)(uintptr_t)ziel;
    stub[p++] = 0x49;
    stub[p++] = 0xBA;
    memcpy(stub + p, &wert, 8);
    p += 8;
    wert = (g64)(uintptr_t)fremd->rückruf_eintritt;
    stub[p++] = 0x49;
    stub[p++] = 0xBB;
    memcpy(stub + p, &wert, 8);
    p += 8;
    stub[p++] = 0x41;
    stub[p++] = 0xFF;
    stub[p++] = 0xE3;
    ziel->stub = bis_bs_code_anlegen(stub, SPF_FREMD_STUB_GRÖSSE);
    if (ziel->stub == NULL)
    {
        *fehler = bis_text("VM: Ausführbarer Speicher für Callbacks nicht verfügbar");
        return NULL;
    }
    bis_sf_hinzufügen(fremd->speicher, &fremd->rückruf_ziele, ziel);
    return ziel->stub;
}

static void
fremd_rückruf_freigeben(SPF_fremd_t* fremd)
{
    for (n64 i = 0; i < bis_sf_anzahl(&fremd->rückruf_ziele); ++i)
    {
        SPF_fremd_rückruf_ziel_t* z = bis_sf_wert(&fremd->rückruf_ziele, i);
        bis_bs_code_freigeben(z->stub, SPF_FREMD_STUB_GRÖSSE);
    }
    bis_sf_leeren(&fremd->rückruf_ziele);
    bis_bs_code_freigeben(fremd->rückruf_eintritt, fremd->rückruf_eintritt_größe);
    fremd->rückruf_eintritt = NULL;
}

SPF_fremd_t*
spf_fremd_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }
    SPF_fremd_t* erg = speicher->Anfordern(speicher, (g64)sizeof(SPF_fremd_t));
    memset(erg, 0, sizeof(SPF_fremd_t));
    erg->speicher = speicher;
    bis_sf_init(&erg->bibliotheken);
    bis_sf_init(&erg->rückruf_ziele);
    return erg;
}

void
spf_fremd_vorbereiten(SPF_fremd_t* fremd)
{
    if (fremd != NULL && fremd->code == NULL)
    {
        (void)fremd_trampolin_bauen(fremd); // ein Fehlschlag wird beim Aufruf gemeldet
    }
}

void
spf_fremd_behalten(SPF_fremd_t* fremd)
{
    if (fremd != NULL)
    {
        fremd->behalten = true;
    }
}

void
spf_fremd_freigeben(SPF_fremd_t* fremd)
{
    if (fremd == NULL || fremd->behalten)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&fremd->bibliotheken); ++i)
    {
        SPF_fremd_bibliothek_t* b = bis_sf_element(&fremd->bibliotheken, i);
        for (g32 g = 0; g < SPF_FREMD_MAX_KENNUNGEN; ++g)
        {
            bis_bs_bibliothek_schließen(b->kennungen[g]);
        }
    }
    bis_sf_leeren(&fremd->bibliotheken);
    fremd_rückruf_freigeben(fremd);
    bis_bs_code_freigeben(fremd->code, fremd->code_größe);
    fremd->code = NULL;
    fremd->c_leeren = NULL;
}

static w32
fremd_endet_auf(BIS_text_t name, const char* endung)
{
    size_t n = strlen(endung);
    return (size_t)name.größe >= n && memcmp(name.daten + name.größe - n, endung, n) == 0;
}

// Wie beim Binden: erst neben der Quelldatei, dann in den Systempfaden
static void*
fremd_datei_laden(const SPF_ir_bibliothek_t* b)
{
    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;

    g32 ordner = 0;
    for (g32 i = 0; i < b->quelldatei.größe; ++i)
    {
        if (bis_bs_pfad_ist_trenner(b->quelldatei.daten[i]))
        {
            ordner = i + 1;
        }
    }
    w32 ist_pfad = false;
    for (g32 i = 0; i < b->name.größe; ++i)
    {
        ist_pfad = ist_pfad || bis_bs_pfad_ist_trenner(b->name.daten[i]);
    }
    w32 absolut = bis_bs_pfad_ist_absolut(b->name);
    // Ohne »./« durchsucht der Lader die Systempfade statt des Verzeichnisses
    const char* hier = ordner == 0 && !absolut ? "./" : "";
    g32 vor_ordner = absolut ? 0 : ordner;

    char pfad[2048];
    snprintf(pfad, sizeof(pfad), win ? "%s%.*s%.*s.dll" : "%s%.*slib%.*s.so",
        hier, (int)vor_ordner, b->quelldatei.daten, (int)b->name.größe, b->name.daten);
    void* kennung = bis_bs_bibliothek_laden(pfad);
    if (kennung == NULL && ist_pfad)
    {
        snprintf(pfad, sizeof(pfad), "%s%.*s%.*s",
            hier, (int)vor_ordner, b->quelldatei.daten, (int)b->name.größe, b->name.daten);
        kennung = bis_bs_bibliothek_laden(pfad);
    }
    if (kennung == NULL && !ist_pfad)
    {
        snprintf(pfad, sizeof(pfad), win ? "%.*s.dll" : "lib%.*s.so", (int)b->name.größe, b->name.daten);
        kennung = bis_bs_bibliothek_laden(pfad);
    }
    return kennung;
}

static SPF_fremd_bibliothek_t*
fremd_bibliothek(SPF_fremd_t* fremd, const SPF_ir_bibliothek_t* b, BIS_text_t* fehler)
{
    w32 ist_c = bis_text_ist_gleich(b->name, bis_text("c"));
    for (n64 i = 0; i < bis_sf_anzahl(&fremd->bibliotheken); ++i)
    {
        SPF_fremd_bibliothek_t* e = bis_sf_element(&fremd->bibliotheken, i);
        if (bis_text_ist_gleich(e->name, b->name) && (ist_c || bis_text_ist_gleich(e->quelldatei, b->quelldatei)))
        {
            return e;
        }
    }

    BIS_text_t leer = bis_text("");
    if (fremd_endet_auf(b->name, ".obj") || fremd_endet_auf(b->name, ".lib") ||
        fremd_endet_auf(b->name, ".o") || fremd_endet_auf(b->name, ".a"))
    {
        *fehler = fremd_meldung(fremd,
            "VM: »%.*s« ist eine statische Bibliothek; die VM lädt nur DLLs und .so. "
            "Statisch binden geht mit --backend x64.%.*s", b->name, leer);
        return NULL;
    }

    // Kopien: Die Namen gehören dem Programm, die Bibliothek bleibt länger geladen (REPL)
    SPF_fremd_bibliothek_t eintrag = {
        .name = fremd_kopie(fremd, b->name),
        .quelldatei = fremd_kopie(fremd, b->quelldatei),
    };
    if (!ist_c)
    {
        eintrag.kennungen[0] = fremd_datei_laden(b);
    }
    else if (spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64)
    {
        eintrag.kennungen[0] = bis_bs_bibliothek_laden("ucrtbase.dll");
    }
    else
    {
        eintrag.kennungen[0] = bis_bs_bibliothek_laden("libc.so.6");
        eintrag.kennungen[1] = bis_bs_bibliothek_laden("libm.so.6");
    }
    if (eintrag.kennungen[0] == NULL)
    {
        *fehler = fremd_meldung(fremd,
            "VM: Die Bibliothek »%.*s« konnte nicht geladen werden (gesucht neben der Quelldatei und in den "
            "Systempfaden). Eine statische Bibliothek bindet nur --backend x64.%.*s", b->name, leer);
        return NULL;
    }
    if (ist_c)
    {
        void* leeren = bis_bs_bibliothek_symbol(eintrag.kennungen[0], "fflush");
        memcpy(&fremd->c_leeren, &leeren, sizeof(leeren));
    }
    bis_sf_hinzufügen(fremd->speicher, &fremd->bibliotheken, eintrag);
    return bis_sf_element(&fremd->bibliotheken, bis_sf_anzahl(&fremd->bibliotheken) - 1);
}

w32
spf_fremd_vorhanden(const SPF_ir_bibliothek_t* bibliothek, BIS_text_t symbol)
{
    (void)bibliothek;
    (void)symbol;
    return true;
}

void*
spf_fremd_symbol(
    SPF_fremd_t* fremd,
    const SPF_ir_bibliothek_t* bibliothek,
    BIS_text_t symbol,
    BIS_text_t* fehler)
{
    SPF_fremd_bibliothek_t* b = fremd_bibliothek(fremd, bibliothek, fehler);
    if (b == NULL)
    {
        return NULL;
    }
    char name[512];
    snprintf(name, sizeof(name), "%.*s", (int)symbol.größe, symbol.daten);
    for (g32 g = 0; g < SPF_FREMD_MAX_KENNUNGEN; ++g)
    {
        void* adresse = bis_bs_bibliothek_symbol(b->kennungen[g], name);
        if (adresse != NULL)
        {
            return adresse;
        }
    }
    *fehler = fremd_meldung(fremd, "VM: Die Bibliothek »%.*s« hat kein Symbol »%.*s«.", b->name, symbol);
    return NULL;
}

// INFO: UBSan prüft sonst Typkennungen vor dem Ziel, die erzeugter Code nicht hat
#if defined(__clang__)
__attribute__((no_sanitize("function")))
#endif
static void
fremd_springen(void* code, SPF_fremd_rahmen_t* rahmen)
{
    SPF_fremd_trampolin_fn trampolin;
    memcpy(&trampolin, &code, sizeof(trampolin));
    trampolin(rahmen);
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
    if (fremd->code == NULL && !fremd_trampolin_bauen(fremd))
    {
        *fehler = bis_text("VM: Ausführbarer Speicher für fremde Aufrufe nicht verfügbar");
        return false;
    }

    w32 win = spf_x64_ziel_host() == SPF_X64_ZIEL_WIN64;
    SPF_fremd_rahmen_t r;
    memset(&r, 0, sizeof(r));
    r.ziel = ziel;
    g32 ganz = 0;
    g32 gleit = 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (win && i < 4)
        {
            // Win64 zählt Positionen: Platz i belegt Ganzzahl- und Gleitkommaregister i
            r.ganz[i] = argumente[i];
            r.gleit[i] = argumente[i];
        }
        else if (!win && zwang_stapel != NULL && zwang_stapel[i])
        {
            // Die ganze Schablone liegt auf dem Stapel, die Register bleiben frei
            if (r.stapel_anzahl >= SPF_FREMD_MAX_STAPEL)
            {
                *fehler = bis_text("VM: Zu viele Argumente für einen fremden Aufruf");
                return false;
            }
            r.stapel[r.stapel_anzahl++] = argumente[i];
        }
        else if (!win && ist_gleit[i] && gleit < 8)
        {
            r.gleit[gleit++] = argumente[i];
        }
        else if (!win && !ist_gleit[i] && ganz < 6)
        {
            r.ganz[ganz++] = argumente[i];
        }
        else if (r.stapel_anzahl < SPF_FREMD_MAX_STAPEL)
        {
            r.stapel[r.stapel_anzahl++] = argumente[i];
        }
        else
        {
            *fehler = bis_text("VM: Zu viele Argumente für einen fremden Aufruf");
            return false;
        }
    }
    r.gleit_anzahl = gleit;
    n64 bytes = r.stapel_anzahl * 8 + (win ? 32 : 0);
    r.bereich = (bytes + 15) & ~(n64)15;

    // Nach dem Sprung `fremd` nicht mehr lesen: ein aufgegebener Faden kehrt eventuell erst
    // zurück, wenn der Speicher des Aufrufers schon freigegeben ist
    int (*c_leeren)(void*) = fremd->c_leeren;
    fremd_springen(fremd->code, &r);

    if (c_leeren != NULL)
    {
        c_leeren(NULL);
    }
    ergebnis->ganz = r.erg_ganz;
    ergebnis->gleit = r.erg_gleit;
    ergebnis->ganz2 = r.erg_ganz2;
    ergebnis->gleit2 = r.erg_gleit2;
    return true;
}
