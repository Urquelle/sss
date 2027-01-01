#include "bis/bs.h"

// Betriebssystemschicht für WebAssembly (wasm32-wasi): ein Faden, keine Prozesse, keine
// fremden Bibliotheken. Dateien liegen in dem Dateisystem, das der Wirt bereitstellt.
#include <stdint.h>
#include <stdlib.h>

#include "bis/bs_posix_gemeinsam.c"

// Hier erwartet der Ersteller die mitgelieferte Bibliothek (»/sss/std«)
#define BIS_WASM_PROGRAMM_VERZEICHNIS "/sss"

BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(bis_betriebssystem_speicher_anfordern)
{
    // size_t hat nur 32 Bit
    if (größe <= 0 || (n64)größe > (n64)SIZE_MAX)
    {
        return NULL;
    }
    return calloc(1, (size_t)größe);
}

BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(bis_betriebssystem_speicher_freigeben)
{
    free(zgr);
}

// Ohne symbolische Verknüpfungen genügt die rein textliche Auflösung
w32
bis_bs_vollständiger_pfad(const char* dateiname, char* ziel, g64 ziel_größe)
{
    if (dateiname == NULL || dateiname[0] == '\0' || ziel == NULL || ziel_größe <= 1)
    {
        return false;
    }

    char verzeichnis[1024] = "";
    if (dateiname[0] != '/' && getcwd(verzeichnis, sizeof(verzeichnis)) == NULL)
    {
        return false;
    }

    char roh[4096];
    int n = snprintf(roh, sizeof(roh), "%s%s%s", verzeichnis, dateiname[0] != '/' ? "/" : "", dateiname);
    if (n <= 0 || n >= (int)sizeof(roh))
    {
        return false;
    }
    return bis_bs_pfad_normalisieren(bis_text(roh), ziel, ziel_größe, NULL);
}

w32
bis_bs_programm_verzeichnis(char* ziel, g64 ziel_größe)
{
    if (ziel == NULL || ziel_größe < (g64)sizeof(BIS_WASM_PROGRAMM_VERZEICHNIS))
    {
        return false;
    }
    memcpy(ziel, BIS_WASM_PROGRAMM_VERZEICHNIS, sizeof(BIS_WASM_PROGRAMM_VERZEICHNIS));
    return true;
}

// Ohne Prozesse gibt es keine Programme zu finden und nichts zwischenzuspeichern
w32
bis_bs_programm_suchen(const char* name, char* ziel, g64 ziel_größe)
{
    (void)name;
    (void)ziel;
    (void)ziel_größe;
    return false;
}

w32
bis_bs_zwischenspeicher_verzeichnis(char* ziel, g64 ziel_größe)
{
    (void)ziel;
    (void)ziel_größe;
    return false;
}

w32
bis_bs_erweiterungen_verzeichnis(char* ziel, g64 ziel_größe)
{
    (void)ziel;
    (void)ziel_größe;
    return false;
}

w32
bis_bs_zustand_verzeichnis(char* ziel, g64 ziel_größe)
{
    (void)ziel;
    (void)ziel_größe;
    return false;
}

w32
bis_bs_datei_anhängen(const char* pfad, BIS_text_t text)
{
    (void)pfad;
    (void)text;
    return false;
}

w32
bis_bs_konsole_roh(w32 ein)
{
    (void)ein;
    return false;
}

g64
bis_bs_konsole_tasten_lesen(char* puffer, g64 größe, g32 millisekunden)
{
    (void)puffer;
    (void)größe;
    (void)millisekunden;
    return -1;
}

w32
bis_bs_konsole_größe(g32* spalten, g32* zeilen)
{
    (void)spalten;
    (void)zeilen;
    return false;
}

w32
bis_bs_datei_umbenennen(const char* von, const char* nach)
{
    (void)von;
    (void)nach;
    return false;
}

void
bis_bs_schlafen_ms(n32 millisekunden)
{
    struct timespec t = { (time_t)(millisekunden / 1000), (long)(millisekunden % 1000) * 1000000L };
    nanosleep(&t, NULL);
}

void
bis_bs_takt_init(BIS_takt_t* takt)
{
    takt->uhr = NULL;
}

void
bis_bs_takt_warten(BIS_takt_t* takt, n32 mikrosekunden)
{
    (void)takt;
    struct timespec t = { (time_t)(mikrosekunden / 1000000U), (long)(mikrosekunden % 1000000U) * 1000L };
    nanosleep(&t, NULL);
}

void
bis_bs_takt_zerstören(BIS_takt_t* takt)
{
    (void)takt;
}

n32
bis_bs_cpu_kerne(void)
{
    return 1U;
}

// Fäden lassen sich nicht starten; Aufrufer arbeiten dann im eigenen Faden weiter.
// Sperren und Bedingungen haben deshalb nichts zu tun.
w32
bis_bs_faden_starten(BIS_faden_t* faden, BIS_faden_fn funktion, void* kontext)
{
    (void)faden;
    (void)funktion;
    (void)kontext;
    return false;
}

w32
bis_bs_faden_warten(BIS_faden_t* faden)
{
    (void)faden;
    return false;
}

void bis_bs_sperre_init(BIS_sperre_t* sperre) { (void)sperre; }
void bis_bs_sperre_zerstören(BIS_sperre_t* sperre) { (void)sperre; }
void bis_bs_sperre_sperren(BIS_sperre_t* sperre) { (void)sperre; }
void bis_bs_sperre_entsperren(BIS_sperre_t* sperre) { (void)sperre; }

void bis_bs_rw_sperre_init(BIS_rw_sperre_t* sperre) { (void)sperre; }
void bis_bs_rw_sperre_zerstören(BIS_rw_sperre_t* sperre) { (void)sperre; }
void bis_bs_rw_sperre_lesen_sperren(BIS_rw_sperre_t* sperre) { (void)sperre; }
void bis_bs_rw_sperre_lesen_entsperren(BIS_rw_sperre_t* sperre) { (void)sperre; }
void bis_bs_rw_sperre_schreiben_sperren(BIS_rw_sperre_t* sperre) { (void)sperre; }
void bis_bs_rw_sperre_schreiben_entsperren(BIS_rw_sperre_t* sperre) { (void)sperre; }

void bis_bs_bedingung_init(BIS_bedingung_t* bedingung) { (void)bedingung; }
void bis_bs_bedingung_zerstören(BIS_bedingung_t* bedingung) { (void)bedingung; }
void bis_bs_bedingung_warten(BIS_bedingung_t* bedingung, BIS_sperre_t* sperre) { (void)bedingung; (void)sperre; }
void bis_bs_bedingung_wecken_einen(BIS_bedingung_t* bedingung) { (void)bedingung; }
void bis_bs_bedingung_wecken_alle(BIS_bedingung_t* bedingung) { (void)bedingung; }

BIS_BETRIEBSSYSTEM_PROZESS_AUSFÜHREN(bis_betriebssystem_prozess_ausführen)
{
    (void)argumente;
    (void)anzahl;
    (void)rückgabe_code_erg;
    if (ausgabe_puffer != NULL && ausgabe_größe > 0)
    {
        ausgabe_puffer[0] = '\0';
    }
    if (ausgabe_länge_erg != NULL)
    {
        *ausgabe_länge_erg = 0;
    }
    return false;
}

void*
bis_bs_bibliothek_laden(const char* pfad)
{
    (void)pfad;
    return NULL;
}

void*
bis_bs_bibliothek_laden_genau(const char* pfad)
{
    (void)pfad;
    return NULL;
}

void*
bis_bs_bibliothek_symbol(void* bibliothek, const char* name)
{
    (void)bibliothek;
    (void)name;
    return NULL;
}

void
bis_bs_bibliothek_schließen(void* bibliothek)
{
    (void)bibliothek;
}

void*
bis_bs_code_anlegen(const n8* code, g64 größe)
{
    (void)code;
    (void)größe;
    return NULL;
}

void
bis_bs_code_freigeben(void* code, g64 größe)
{
    (void)code;
    (void)größe;
}

void*
bis_bs_code_bereich_anlegen(g64 größe)
{
    (void)größe;
    return NULL;
}

w32
bis_bs_code_bereich_schreiben(void* bereich, g64 versatz, const n8* code, g64 größe)
{
    (void)bereich;
    (void)versatz;
    (void)code;
    (void)größe;
    return false;
}

void
bis_bs_code_bereich_freigeben(void* bereich, g64 größe)
{
    (void)bereich;
    (void)größe;
}

void*
bis_bs_bereich_reservieren(n64 größe)
{
    (void)größe;
    return NULL;
}

w32
bis_bs_bereich_belegen(void* anfang, n64 größe)
{
    (void)anfang;
    (void)größe;
    return false;
}

void
bis_bs_bereich_freigeben(void* bereich, n64 größe)
{
    (void)bereich;
    (void)größe;
}

w32
bis_bs_speicher_lesen(const void* quelle, void* ziel, g64 größe)
{
    n64 ende = (n64)__builtin_wasm_memory_size(0) * 65536;
    n64 adr = (n64)(uintptr_t)quelle;
    if (größe < 0 || adr > ende || (n64)größe > ende - adr)
    {
        return false;
    }
    memcpy(ziel, quelle, (size_t)größe);
    return true;
}

w32
bis_bs_leitungen_trennen(FILE** ein, FILE** aus, FILE** programm, FILE** eingabe, FILE** einwurf)
{
    (void)ein;
    (void)aus;
    (void)programm;
    (void)eingabe;
    (void)einwurf;
    return false;
}

w32
bis_bs_eingabe_aus_datei(const char* pfad)
{
    (void)pfad;
    return false;
}

w32
bis_bs_leitung_schreiben(FILE* leitung, const char* daten, g64 größe)
{
    (void)leitung;
    (void)daten;
    (void)größe;
    return false;
}

void
bis_bs_prozess_abbrechen(int code)
{
    _Exit(code);
}

void
bis_bs_leitungen_programm_schließen(void)
{
}

g64
bis_bs_leitung_lesen(FILE* leitung, char* puffer, g64 größe)
{
    ssize_t n = read(fileno(leitung), puffer, (size_t)größe);
    return n > 0 ? (g64)n : 0;
}

w32
bis_bs_hat_fäden(void)
{
    return false;
}

w32
bis_bs_hat_verknüpfungen(void)
{
    return false;
}

w32
bis_bs_verzeichnis_anlegen(const char* pfad)
{
    (void)pfad;
    return false;
}

w32
bis_bs_verzeichnis_löschen(const char* pfad)
{
    (void)pfad;
    return false;
}

// Ein Arbeitsordner ist hier nicht zu durchsuchen; so braucht der Wirt auch kein `fd_readdir`
w32
bis_bs_verzeichnis_auflisten(const char* pfad, BIS_Verzeichnis_Besuch* besuchen, void* kontext)
{
    (void)pfad;
    (void)besuchen;
    (void)kontext;
    return false;
}
