// Fasern in der VM (k/fibers.md, 9.5), eingebunden von vm_faden.c.
//
// Zeitplaner, Wechsel und Warten sind dieselben wie in nativen Programmen (rt/sss_faser.h). Jede Faser führt auf ihrem
// eigenen C-Stapel den Interpreter aus; deshalb darf sie auch in einem Callback aus C heraus wechseln. Die Arbeiterfäden
// gehören dem Prozess, nicht dem Lauf: REPL und Bibliothek führen viele Läufe nacheinander aus.
//
// Was vom Stapel einer Faser noch nicht belegt ist, kennt `SPF_vm_faden_t` (`reg_ende`, `rahmen_ende`, `sp_grenze`). Der
// Maschinencode nimmt das als Ende und gibt dort an den Interpreter ab, und der belegt den nächsten Abschnitt.

#define SPF_VM_FASER_BEREICH (16ULL * 1024ULL * 1024ULL * 1024ULL) // nur reserviert, für die lokalen Variablen aller Fasern
#define SPF_VM_FASER_SCHRITT (16ULL * 1024ULL)
#define SPF_VM_FASER_SYSTEM  (1024ULL * 1024ULL) // C-Stapel: Interpreter, Callbacks und fremder Code
#define SPF_VM_FASER_SYSTEM_INSPEKTION (8ULL * 1024ULL * 1024ULL) // dort übersetzt der Inspektor auch Aufrufe in Ausdrücken

// So liegt eine Faser in der `arena`, die ihr der Zeitplaner mitgibt: SPF_vm_faden_t, Rahmen, Register
#define SPF_VM_FASER_RAHMEN_GRÖSSE \
    (((n64)SPF_VM_MAX_AUFRUF_TIEFE * sizeof(SPF_vm_rahmen_t) + SPF_VM_FASER_SEITE - 1) / SPF_VM_FASER_SEITE * SPF_VM_FASER_SEITE)
#define SPF_VM_FASER_REGISTER_GRÖSSE ((n64)SPF_VM_REGISTER_STAPEL_GRÖSSE * sizeof(SPF_vm_wert_t))
#define SPF_VM_FASER_ARENA (SPF_VM_FASER_SEITE + SPF_VM_FASER_RAHMEN_GRÖSSE + SPF_VM_FASER_REGISTER_GRÖSSE)
_Static_assert(sizeof(SPF_vm_faden_t) <= SPF_VM_FASER_SEITE, "SPF_vm_faden_t passt nicht in die erste Seite einer Faser");

static void vm_lauf_fehler(SPF_vm_lauf_t* lauf, BIS_text_t meldung, SPF_backend_stelle_t stelle, w32 gesteuert);

#if defined(__wasm__)

// Ohne Fäden hat kein Lauf einen SPF_vm_faden_t
static w32 vm_faser_reicht(SPF_vm_faden_t* faden, const SPF_vm_wert_t* reg_bis, const SPF_vm_rahmen_t* rahmen_bis)
{
    (void)faden; (void)reg_bis; (void)rahmen_bis;
    return true;
}
static w32 vm_faser_sp_reicht(SPF_vm_faden_t* faden, n64 bis) { (void)faden; (void)bis; return false; }
static void vm_faser_nachgeben(SPF_vm_faden_t* faden) { (void)faden; }
static void vm_faser_in_c(SPF_vm_faden_t* faden, w32 in_c) { (void)faden; (void)in_c; }
static const char* vm_faser_starten(
    SPF_vm_faden_t* aufrufer, n64 routine_wert, n64 daten, n64 stapel_größe, n64 umgebung_adr, n64* gestartet)
{
    (void)aufrufer; (void)routine_wert; (void)daten; (void)stapel_größe; (void)umgebung_adr;
    *gestartet = 0;
    return NULL;
}
static n64 vm_adresse_warten(SPF_vm_faden_t* faden, n64 adresse, n64 erwartet, g64 nanos)
{
    (void)faden; (void)adresse; (void)erwartet; (void)nanos;
    return 1;
}
static const char* vm_faser_darf_warten(const SPF_vm_faden_t* faden, g64 nanos) { (void)faden; (void)nanos; return NULL; }
static void vm_adresse_wecken(n64 adresse, n64 anzahl) { (void)adresse; (void)anzahl; }
static const char* vm_faser_dienst(SPF_vm_faden_t* faden, n64 welcher, n64 argument, n64* ergebnis)
{
    (void)faden; (void)welcher; (void)argument;
    *ergebnis = 0;
    return NULL;
}
static w32 vm_fasern_netz_abbrechen(SPF_vm_lauf_t* lauf) { (void)lauf; return true; }
static void vm_fasern_wecken(SPF_vm_lauf_t* lauf) { (void)lauf; }
static w32 vm_fasern_abfangen(SPF_vm_lauf_t* lauf, n64 frist) { (void)lauf; (void)frist; return true; }

#else

// Was die VM je Faden führt. Alles Übrige steht in SPF_vm_faden_t
typedef struct
{
    vm_rückruf_kontext_t* rückruf;
} sss_rt_zustand_t;

static void sss_rt_zustand_lesen(sss_rt_zustand_t* z) { z->rückruf = vm_rückruf_kontext_lesen(); }
static void sss_rt_zustand_setzen(const sss_rt_zustand_t* z) { vm_rückruf_kontext_setzen(z->rückruf); }

static void
sss_faden_panik(const char* meldung)
{
    fprintf(stderr, "Laufzeitfehler: %s\n", meldung);
    fflush(stderr);
    exit(1);
}

static void vm_faser_ausführen(SPF_vm_faden_t* faden);

#if defined(_WIN32)
#include <process.h>
#else
#include <pthread.h>
#endif
#define SSS_FASER_VM 1
#define SSS_FASER_VORRAT 256 // der Prozess lebt weiter: REPL und Sprachserver sollen die Stapel nicht ewig behalten
#define SSS_FASER_AUSFÜHREN(f) vm_faser_ausführen((SPF_vm_faden_t*)(void*)(f)->arena)
#include "rt/sss_faser.h"

// Belegt ab `anfang` mindestens `bedarf` von höchstens `ende` Bytes; `belegt` sagt, wie viel es schon ist
static w32
vm_faser_belegen(n8* anfang, n64* belegt, n64 bedarf, n64 ende)
{
    if (bedarf <= *belegt)
    {
        return true;
    }
    if (bedarf > ende)
    {
        return false;
    }
    n64 neu = vm_ausrichten(bedarf, SPF_VM_FASER_SCHRITT);
    neu = neu < *belegt * 2 ? *belegt * 2 : neu;
    neu = neu > ende ? ende : neu;
    if (!bis_bs_bereich_belegen(anfang + *belegt, neu - *belegt))
    {
        return false;
    }
    *belegt = neu;
    return true;
}

static w32
vm_faser_stapel_belegen(SPF_vm_faden_t* faden, n64 reg_bytes, n64 rahmen_bytes)
{
    w32 gut = vm_faser_belegen((n8*)faden->reg_stapel, &faden->reg_belegt, reg_bytes, SPF_VM_FASER_REGISTER_GRÖSSE) &&
        vm_faser_belegen((n8*)faden->rahmen_stapel, &faden->rahmen_belegt, rahmen_bytes, SPF_VM_FASER_RAHMEN_GRÖSSE);
    faden->reg_ende = (SPF_vm_wert_t*)(void*)((n8*)faden->reg_stapel + faden->reg_belegt);
    faden->rahmen_ende = faden->rahmen_stapel + faden->rahmen_belegt / sizeof(SPF_vm_rahmen_t);
    return gut;
}

// Ob die Stapel bis vor `reg_bis` und `rahmen_bis` belegt sind, notfalls jetzt. Die Kapazität hat der Aufrufer geprüft,
// unwahr heißt also: kein Speicher mehr
static w32
vm_faser_reicht(SPF_vm_faden_t* faden, const SPF_vm_wert_t* reg_bis, const SPF_vm_rahmen_t* rahmen_bis)
{
    if (faden == NULL || !faden->ist_faser || (reg_bis <= faden->reg_ende && rahmen_bis <= faden->rahmen_ende))
    {
        return true;
    }
    n64 reg_bytes = (n64)((const n8*)reg_bis - (const n8*)faden->reg_stapel);
    n64 rahmen_bytes = (n64)((const n8*)rahmen_bis - (const n8*)faden->rahmen_stapel);
    return vm_faser_stapel_belegen(faden, reg_bytes > SPF_VM_FASER_REGISTER_GRÖSSE ? SPF_VM_FASER_REGISTER_GRÖSSE : reg_bytes,
        rahmen_bytes > SPF_VM_FASER_RAHMEN_GRÖSSE ? SPF_VM_FASER_RAHMEN_GRÖSSE : rahmen_bytes);
}

// Dasselbe für die lokalen Variablen; `bis` ist ein Versatz im VM-Speicher. Auch unwahr, wenn der Stapel dafür zu klein ist
static w32
vm_faser_sp_reicht(SPF_vm_faden_t* faden, n64 bis)
{
    if (faden == NULL || !faden->ist_faser)
    {
        return false;
    }
    SPF_vm_faserblock_t* b = faden->faserblock;
    SPF_vm_lauf_t* lauf = faden->lauf;
    n64 vorher = b->belegt;
    w32 gut = vm_faser_belegen(lauf->mem + b->versatz, &b->belegt, bis - b->versatz, b->größe);
    // Ab jetzt dürfen auch andere darauf zugreifen, denen jemand die Adresse gibt
    n8* seiten = (n8*)(uintptr_t)lauf->faserbereich.faser_seiten +
        (n64)(lauf->mem + b->versatz - lauf->faserbereich.fasern) / SPF_VM_FASER_SEITE;
    for (n64 s = vorher / SPF_VM_FASER_SEITE; s < b->belegt / SPF_VM_FASER_SEITE; ++s)
    {
        __atomic_store_n(&seiten[s], 1, __ATOMIC_RELEASE);
    }
    faden->sp_grenze = b->versatz + b->belegt;
    return gut;
}

// Die Uhr des Profils geht nur für die Faser, die gerade läuft. Was ihr bis hierher gutgeschrieben ist, bucht sie danach
static void
vm_faser_profil_anhalten(SPF_vm_faden_t* faden)
{
    if (faden->ist_faser && faden->profil != NULL)
    {
        vm_profil_abmelden(faden->profil);
    }
}

static void
vm_faser_profil_fortsetzen(SPF_vm_faden_t* faden)
{
    if (faden->ist_faser && faden->profil != NULL)
    {
        vm_profil_anmelden(faden->profil->profil, faden->profil, faden->profil->anfang);
    }
}

// Lässt andere Fasern an die Reihe; in einem Faden und zusammengehalten ohne Wirkung. Mitten in einem mehrteiligen `#ausgabe` bleibt sie dran,
// denn die Sperre dafür gehört dem Arbeiterfaden
static void
vm_faser_nachgeben(SPF_vm_faden_t* faden)
{
    if (faden != NULL && faden->ist_faser && !faden->ausgabe_gesperrt && faden->zusammengehalten == 0)
    {
        vm_faser_profil_anhalten(faden);
        sss_faser_anhalten(sss_faser_diese(), SSS_FASER_GIBT_NACH);
        vm_faser_profil_fortsetzen(faden);
    }
}

// Um jeden Aufruf in C: Steckt sie dort fest, gibt der Überwacher ihren Platz einem anderen. Danach stellt sie sich beim
// nächsten Sprung an
static void
vm_faser_in_c(SPF_vm_faden_t* faden, w32 in_c)
{
    if (!faden->ist_faser)
    {
        return;
    }
    sss_fremd_stand_t* stand = sss_fremd_stand_dieser();
    __atomic_store_n(&stand->in_c, in_c ? 1 : 0, __ATOMIC_RELAXED);
    if (!in_c && __atomic_load_n(&stand->ersetzt, __ATOMIC_RELAXED) != 0)
    {
        faden->wechsel_fällig = true;
    }
}

// NULL oder die Meldung eines Laufzeitfehlers
static const char*
vm_faser_darf_warten(const SPF_vm_faden_t* faden, g64 nanos)
{
    return nanos != 0 && faden->ist_faser && faden->zusammengehalten > 0 ? "VM: " SSS_FASER_MELDUNG_WARTEN : NULL;
}

// Wie sss_rt_adresse_warten. Kehrt auch zurück, wenn der Lauf endet; der Interpreter merkt das vor dem nächsten Befehl.
// Ein angefangenes `#ausgabe` gibt den Platz solange her, sonst käme niemand mehr zum Wecken
static n64
vm_adresse_warten(SPF_vm_faden_t* faden, n64 adresse, n64 erwartet, g64 nanos)
{
    w32 ausgabe = faden->ausgabe_gesperrt;
    vm_lauf_ausgabe_freigeben(faden);
    vm_faser_profil_anhalten(faden);
    n64 erg = (n64)sss_adresse_warten((const int64_t*)(uintptr_t)adresse, (int64_t)erwartet, nanos,
        (const int32_t*)&faden->lauf->abbruch);
    vm_faser_profil_fortsetzen(faden);
    if (ausgabe && !vm_lauf_abgebrochen(faden->lauf))
    {
        vm_lauf_ausgabe_sperren(faden);
    }
    return erg;
}

static void
vm_adresse_wecken(n64 adresse, n64 anzahl)
{
    sss_adresse_wecken((const int64_t*)(uintptr_t)adresse, anzahl > INT64_MAX ? INT64_MAX : (int64_t)anzahl);
}

// Wie sss_rt_faser_dienst. NULL oder die Meldung eines Laufzeitfehlers
static const char*
vm_faser_dienst(SPF_vm_faden_t* faden, n64 welcher, n64 argument, n64* ergebnis)
{
    *ergebnis = 0;
    if (welcher != SSS_FASER_DIENST_ZUSAMMENHALTEN && welcher != SSS_FASER_DIENST_LOSLASSEN)
    {
        // Ein Netzpunkt geht von einer Faser an die nächste, wie unter einer Sperre
        SPF_vm_rennen_t* rennen = faden->lauf->rennen;
        if (welcher == SSS_FASER_DIENST_PUNKT_ABGEBEN && rennen_prüft(rennen))
        {
            vm_rennen_treffen(rennen, faden->renn_platz, argument, RENNEN_ENTSPERREN);
        }
        *ergebnis = (n64)sss_faser_dienst((int64_t)welcher, (int64_t)argument);
        if (welcher == SSS_FASER_DIENST_PUNKT_NEHMEN && rennen_prüft(rennen))
        {
            vm_rennen_treffen(rennen, faden->renn_platz, *ergebnis, RENNEN_SPERREN);
        }
        return NULL;
    }
    if (!faden->ist_faser)
    {
        return NULL;
    }
    if (welcher == SSS_FASER_DIENST_LOSLASSEN && faden->zusammengehalten == 0)
    {
        return "VM: " SSS_FASER_MELDUNG_FREIGEBEN;
    }
    faden->zusammengehalten += welcher == SSS_FASER_DIENST_ZUSAMMENHALTEN ? 1 : -1;
    return NULL;
}

// Wenn niemand mehr läuft, aber bevor der Speicher frei wird oder der nächsten Eingabe einer Sitzung gehört: Ein angefangener
// Empfang schriebe sonst noch hinein. Unwahr: Er lässt sich nicht abbrechen
static w32
vm_fasern_netz_abbrechen(SPF_vm_lauf_t* lauf)
{
    const n8* ende = lauf->faserbereich.fasern != NULL
        ? lauf->faserbereich.fasern + lauf->faserbereich.faser_größe
        : lauf->mem + lauf->mem_größe;
    return !lauf->mit_fasern || sss_netz_abbrechen(lauf->mem, ende);
}

// Nach dem Setzen von `abbruch`: Wer an einer Adresse wartet, sieht sonst nie, dass der Lauf zu Ende ist
static void
vm_fasern_wecken(SPF_vm_lauf_t* lauf)
{
    if (lauf->mit_fasern)
    {
        sss_abbruch_wecken((const int32_t*)&lauf->abbruch);
    }
}

// Unter `lauf->sperre`; NULL: kein Platz
static SPF_vm_faserblock_t*
vm_faserblock_holen(SPF_vm_lauf_t* lauf, n64 größe)
{
    for (SPF_vm_faserblock_t** stelle = &lauf->faserblöcke; *stelle != NULL; stelle = &(*stelle)->danach)
    {
        SPF_vm_faserblock_t* b = *stelle;
        if (b->größe >= größe)
        {
            *stelle = b->danach;
            return b;
        }
    }
    if (größe > lauf->faser_ende - lauf->faser_frei)
    {
        return NULL;
    }
    SPF_vm_faserblock_t* b = (SPF_vm_faserblock_t*)calloc(1, sizeof(SPF_vm_faserblock_t));
    if (b != NULL)
    {
        b->versatz = lauf->faser_frei;
        b->größe = größe;
        lauf->faser_frei += größe;
    }
    return b;
}

// Unter `lauf->sperre`
static void
vm_faserblock_zurücklegen(SPF_vm_lauf_t* lauf, SPF_vm_faserblock_t* b)
{
    b->danach = lauf->faserblöcke;
    lauf->faserblöcke = b;
}

static void
vm_faser_ausführen(SPF_vm_faden_t* faden)
{
    SPF_vm_lauf_t* lauf = faden->lauf;
    SPF_vm_wert_t argument = { .n = faden->daten };
    SPF_backend_ergebnis_t erg = { .erfolgreich = true };
    SPF_vm_profil_faden_t profil = {0};
    // Kommt sie erst nach dem Ende des Laufs an die Reihe, ist `prog` vielleicht schon fort
    if (!vm_lauf_abgebrochen(lauf))
    {
        if (lauf->profil != NULL)
        {
            faden->profil = &profil;
            vm_profil_anmelden(lauf->profil, faden->profil, faden->rahmen_stapel);
        }
        erg = vm_routine_ausführen_intern(
            lauf->speicher, lauf->prog, faden->routine_id, lauf->mem, lauf->mem_größe, &faden->sp, faden->umgebung_adr,
            faden->reg_stapel, faden->rahmen_stapel, 0, &faden->schritte, &lauf->opt, faden, &argument);
        if (faden->profil != NULL)
        {
            vm_profil_abmelden(faden->profil);
            faden->profil = NULL;
        }
    }
    vm_lauf_ausgabe_freigeben(faden);
    if (!erg.erfolgreich && !vm_lauf_abgebrochen(lauf))
    {
        vm_lauf_fehler(lauf, erg.fehler_text, erg.fehler_stelle, erg.panik_gesteuert);
    }

    bis_bs_sperre_sperren(&lauf->sperre);
    lauf->verbraucht += faden->schritte;
    lauf->rest_schritte += faden->kontingent;
    vm_rennen_beenden(lauf->rennen, faden->renn_platz);
    vm_faserblock_zurücklegen(lauf, faden->faserblock);
    if (faden->davor != NULL) faden->davor->danach = faden->danach; else lauf->fasern = faden->danach;
    if (faden->danach != NULL) faden->danach->davor = faden->davor;
    lauf->fasern_anzahl -= 1;
    bis_bs_sperre_entsperren(&lauf->sperre); // ab hier kann der Lauf fort sein
}

// Setzt `gestartet`, wenn die Faser läuft. Rückgabe NULL oder die Meldung eines Laufzeitfehlers.
static const char*
vm_faser_starten(
    SPF_vm_faden_t* aufrufer, n64 routine_wert, n64 daten, n64 stapel_größe, n64 umgebung_adr, n64* gestartet)
{
    SPF_vm_lauf_t* lauf = aufrufer->lauf;
    *gestartet = 0;
    if ((routine_wert & SPF_VM_ROUTINENWERT) == 0)
    {
        return "VM: Faser mit leerem Routinenwert gestartet";
    }
    n64 routine_id = routine_wert & ~SPF_VM_ROUTINENWERT;
    if (routine_id >= bis_sf_anzahl(&lauf->prog->routinen))
    {
        return "VM: Ungültige Routine für eine Faser";
    }

    n64 umg_größe = lauf->prog->umgebung_größe > 0 ? (n64)lauf->prog->umgebung_größe : 64;
    n64 umg_platz = vm_ausrichten(umg_größe, 16);
    const n8* umg_quelle = vm_bereich(lauf->mem, lauf->opt.fremd != NULL ? SPF_VM_OHNE_GRENZE : lauf->mem_größe,
        vm_faden_bereiche(aufrufer), umgebung_adr, umg_größe);
    if (umg_quelle == NULL)
    {
        return "VM: Ungültige umgebung beim Start einer Faser";
    }
    if (stapel_größe > SPF_VM_FASER_BEREICH || !sss_arbeiter_bereitstellen())
    {
        return NULL;
    }
    n64 block_größe = vm_ausrichten(umg_platz + (stapel_größe < 4096 ? 4096 : stapel_größe), SPF_VM_FASER_SEITE);

    sss_faser_t* f = sss_faser_holen(
        SPF_VM_FASER_ARENA, lauf->opt.inspektion != NULL ? SPF_VM_FASER_SYSTEM_INSPEKTION : SPF_VM_FASER_SYSTEM);
    if (f == NULL)
    {
        return NULL;
    }
    SPF_vm_faden_t* faden = (SPF_vm_faden_t*)(void*)f->arena;
    w32 gut = bis_bs_bereich_belegen(f->arena, SPF_VM_FASER_SEITE);
    if (gut)
    {
        // Was eine frühere Faser auf diesem Stapel belegt hat, bleibt belegt
        *faden = (SPF_vm_faden_t){
            .lauf = lauf, .kennung = SPF_VM_KENNUNG_FASER, .starter = aufrufer->kennung, .ist_faser = true,
            .routine_id = (g32)routine_id, .daten = daten,
            .reg_belegt = faden->reg_belegt, .rahmen_belegt = faden->rahmen_belegt,
            .rahmen_stapel = (SPF_vm_rahmen_t*)(void*)(f->arena + SPF_VM_FASER_SEITE),
            .reg_stapel = (SPF_vm_wert_t*)(void*)(f->arena + SPF_VM_FASER_SEITE + SPF_VM_FASER_RAHMEN_GRÖSSE),
        };
        gut = vm_faser_stapel_belegen(faden, SPF_VM_FASER_SEITE, SPF_VM_FASER_SEITE);
    }
    if (gut)
    {
        bis_bs_sperre_sperren(&lauf->sperre);
        SPF_vm_faserblock_t* b = vm_lauf_abgebrochen(lauf) ? NULL : vm_faserblock_holen(lauf, block_größe);
        faden->faserblock = b;
        gut = b != NULL;
        if (gut && !vm_faser_sp_reicht(faden, b->versatz + umg_platz + 1))
        {
            vm_faserblock_zurücklegen(lauf, b);
            gut = false;
        }
        if (gut)
        {
            faden->umgebung_adr = vm_adresse(lauf->mem, b->versatz);
            faden->sp = b->versatz + umg_platz;
            n8* umg = lauf->mem + b->versatz;
            memcpy(umg, umg_quelle, (size_t)umg_größe);
            faden->index = vm_lauf_index_neu(lauf);
            memcpy(umg, &faden->index, sizeof(faden->index));
            vm_rennen_vergessen(lauf->rennen, faden->umgebung_adr, b->belegt);
            faden->renn_platz = vm_rennen_starten(lauf->rennen, aufrufer->renn_platz, faden->index, true);

            faden->danach = lauf->fasern;
            if (lauf->fasern != NULL) lauf->fasern->davor = faden;
            lauf->fasern = faden;
            lauf->fasern_anzahl += 1;
        }
        bis_bs_sperre_entsperren(&lauf->sperre);
    }
    if (!gut)
    {
        sss_faser_zurücklegen(f);
        return NULL;
    }
    f->zustand.rückruf = NULL;
    __atomic_fetch_add(&sss_fasern_lebend, 1, __ATOMIC_ACQ_REL);
    sss_fasern_bereit(f, f, 1, 0);
    *gestartet = 1;
    return NULL;
}

// Wartet nach einem Abbruch höchstens bis `frist`, dass alle Fasern des Laufs enden; unwahr: Eine hängt noch. Endet das
// Programm regulär, halten Fasern es nicht auf, die gerade in C warten
static w32
vm_fasern_abfangen(SPF_vm_lauf_t* lauf, n64 frist)
{
    BIS_betriebssystem_t bs = bis_bs();
    for (;;)
    {
        bis_bs_sperre_sperren(&lauf->sperre);
        n64 anzahl = lauf->fasern_anzahl;
        w32 alle_fremd = true;
        for (const SPF_vm_faden_t* f = lauf->fasern; f != NULL && alle_fremd; f = f->danach)
        {
            alle_fremd = __atomic_load_n(&f->im_fremden, __ATOMIC_SEQ_CST) != 0;
        }
        bis_bs_sperre_entsperren(&lauf->sperre);
        if (anzahl == 0)
        {
            return true;
        }
        if (bis_bs_zeit_ns(&bs) >= frist || (lauf->regulär && alle_fremd))
        {
            return false;
        }
        bis_bs_schlafen_ms(1);
    }
}

#endif
