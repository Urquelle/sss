#include "x64_prüfungen.h"
#include "spf/x64_regalloc.h"

#include "spf/backend.h"
#include "spf/comptime.h"
#include "spf/lexer.h"
#include "spf/opt.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/x64.h"
#include "spf/zone.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

X64_Prüfer
x64_prüfer(void)
{
    X64_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

static void
x64_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    X64_Prüfer* prüfer,
    BIS_text_t name,
    X64_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
x64_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    X64_Prüfer* prüfer,
    FILE* ausgabe)
{
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Schleifen belegen Stapelspeicher nur einmal"), x64_prüfer_schleifen_speicher_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Kodierer, REX-Regeln & Marken-Auflösung"), x64_prüfer_kodierer_und_marken_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Kurze Sprünge: Grenzen, Marken & Relokationen"), x64_prüfer_kurze_sprünge_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Schleifen ausrichten: Füllung, Marken & kurze Sprünge"), x64_prüfer_schleifen_ausrichten_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Blöcke innerster Schleifen stehen beisammen (-O0/-O2)"), x64_prüfer_schleifen_beisammen_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Befehle mit Speicheroperanden"), x64_prüfer_speicheroperanden_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Auswahl: gefaltete Werte & verschmolzene Kopien"), x64_prüfer_auswahl_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 ALLOKA im Rahmen & Schleifentiefe"), x64_prüfer_rahmen_alloka_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Linear-Scan-Registerallokation (Win64 & SysV, Spills, Calls)"), x64_prüfer_linear_scan_regalloc_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Auslagern nach Schleifentiefe, RCX & RDX für Werte"), x64_prüfer_auslagern_nach_tiefe_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 COFF (.obj) & ELF64 (.o) Objektdatei-Struktur"), x64_prüfer_coff_und_elf64_objekt_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Inspektionsdaten: Abwicklung, CodeView & DWARF"), x64_prüfer_inspektion_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Inspektionsdaten: Darstellung in gdb & lldb"), x64_prüfer_darstellung_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Native E2E Ausführung (-O0/-O2, ABI >6 Args, SSE2, *dyn)"), x64_prüfer_nativ_e2e_und_abi_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Laufzeit-Sicherheit nativ (Überlauf, Div0 & Umbruch)"), x64_prüfer_nativ_sicherheit_und_fallen_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 N128/G128 nativ: Registerpaare, Aufrufe & Falten (-O0/-O2)"), x64_prüfer_nativ_128_bit_registerpaare_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("D32 rundet jedes Zwischenergebnis, VM und nativ (-O0/-O2)"), x64_prüfer_d32_genauigkeit_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 RCX & RDX: Werte neben Befehlen mit festen Registern (-O0/-O2)"), x64_prüfer_feste_register_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Teilen durch Konstanten wie mit DIV (-O0/-O2)"), x64_prüfer_teilen_durch_konstanten_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 #ausgabe: strukturierte Debug-Ausgabe VM vs. nativ (-O0/-O2)"), x64_prüfer_debug_ausgabe_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Stufe 1 & H1/H2/H3/H5 nativ vs. VM (-O0/-O2)"), x64_prüfer_stdlib_stufe1_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 mit-Block (MitRahmen) nativ vs. VM (-O0/-O2)"), x64_prüfer_mit_block_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Einbettung: geerbte Verträge, Assoziiertes, Muster & »mit Farbe.« nativ vs. VM (-O0/-O2)"), x64_prüfer_einbettung_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Vereinigungen nativ vs. VM (-O0/-O2)"), x64_prüfer_vereinigung_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Typkonstanten nativ vs. VM (-O0/-O2)"), x64_prüfer_typkonstanten_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Kurze Verzweigungen ohne Sprung (CMOV)"), x64_prüfer_wählen_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Kurze Verzweigungen mit Überlaufprüfung"), x64_prüfer_wählen_mit_überlauf_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Volle VM-Parität auf 12 Beispielprogrammen in d/"), x64_prüfer_alle_beispiele_parität_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Eingebettete Laufzeit (ohne q/rt/sss_rt.c)"), x64_prüfer_eingebettete_laufzeit_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Übersetzte Laufzeit im Zwischenspeicher"), x64_prüfer_laufzeit_zwischenspeicher_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Ordnung auf Texten wie in der VM"), x64_prüfer_text_ordnung_prüfen, ausgabe);
    x64_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("x64 Ausgabe ohne Verzeichnisanteil & mit Umlaut"), x64_prüfer_ausgabe_ohne_verzeichnis_prüfen, ausgabe);
}

// Ergebnis bis einschließlich »#!«; der Senker liest es nur, es reicht also für mehrere Varianten
typedef struct QS_x64_frontend_t QS_x64_frontend_t;
struct QS_x64_frontend_t
{
    SPF_schöpfer_t schöpfer;
    SYN_asb_t* asb;
    SEM_t* semantik;
};

// `erg` muss an seinem Platz bleiben: die Semantik zeigt auf den Schöpfer darin
static w32
qs_x64_frontend(
    BIS_speicher_t* sp,
    BIS_betriebssystem_t bs,
    BIS_text_t dateiname,
    BIS_text_t quelltext,
    QS_x64_frontend_t* erg)
{
    erg->schöpfer = spf_schöpfer(sp, sp, bs);
    SPF_schöpfer_t* sch = &erg->schöpfer;
    SPF_diagnostik_t* diag = spf_diagnostik(sp);

    SPF_lexer_t* lex = spf_lexer(sp, dateiname, quelltext);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(sch, lex, 0);
    spf_diagnostik_übernehmen(sp, diag, &lex->diagnostik);

    SPF_syntax_t* syn = spf_syntax(sch, dateiname, glieder);
    erg->asb = spf_syn_starten(syn, 0);
    spf_diagnostik_übernehmen(sp, diag, &syn->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag)) return false;

    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), system);
    sem_system_zone_init(sp, system);
    erg->semantik = sem_neu(sp, erg->asb, system, global);
    sem_starten(sch, erg->semantik, true);
    spf_diagnostik_übernehmen(sp, diag, erg->semantik->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag)) return false;

    SPF_comptime_optionen_t ct_opt = { .max_schritte = SPF_COMPTIME_STANDARD_FUEL, .ausgabe = NULL, .ausgabe_puffer = NULL };
    return spf_comptime_ausführen(sp, sch, erg->asb, erg->semantik, ct_opt);
}

// Unoptimierte IR. Das Modul liegt in `sp`, das eine andere Arena als die des Frontends sein darf
static SPF_ir_modul_t*
qs_x64_senken(BIS_speicher_t* sp, QS_x64_frontend_t* frontend, SPF_sicherheits_modus_e modus)
{
    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, &frontend->schöpfer, frontend->asb, frontend->semantik);
    senker->sicherheits_modus = modus;
    return spf_senker_ausführen(senker);
}

static SPF_ir_modul_t*
qs_x64_text_zu_ir(
    BIS_speicher_t* sp,
    BIS_betriebssystem_t bs,
    BIS_text_t dateiname,
    BIS_text_t quelltext,
    SPF_sicherheits_modus_e modus,
    SPF_opt_stufe_e opt_stufe)
{
    QS_x64_frontend_t frontend = {0};
    if (!qs_x64_frontend(sp, bs, dateiname, quelltext, &frontend)) return NULL;

    SPF_ir_modul_t* modul = qs_x64_senken(sp, &frontend, modus);
    if (modul == NULL) return NULL;

    if (!spf_opt_modul_ausführen(sp, &frontend.schöpfer, modul, opt_stufe, spf_diagnostik(sp), NULL))
    {
        return NULL;
    }
    return modul;
}

static void
qs_x64_zeilenenden_normalisieren(char* str)
{
    if (str == NULL) return;
    char* w = str;
    for (char* r = str; *r != '\0'; ++r)
    {
        if (*r != '\r')
        {
            *w++ = *r;
        }
    }
    *w = '\0';
}

static w32
qs_x64_nativ_bauen_und_ausführen(
    BIS_speicher_t* sp,
    BIS_betriebssystem_t* bs,
    SPF_ir_modul_t* modul,
    const char* exe_pfad,
    g32* exit_code_erg,
    char* ausgabe_puffer,
    g64 ausgabe_größe)
{
    SPF_diagnostik_t* diag = spf_diagnostik(sp);
    SPF_backend_t backend = spf_x64_backend();
    SPF_x64_artefakt_t* art = (SPF_x64_artefakt_t*)backend.Übersetzen(sp, modul, diag);
    if (art == NULL) return false;

    if (!spf_x64_verknüpfen(sp, bs, art, bis_text((char*)exe_pfad), diag))
    {
        for (g32 i = 0; i < bis_feld_anzahl(diag->meldungen); ++i)
        {
            BIS_text_t text = ((SPF_meldung_t*)bis_feld_zgr_element(diag->meldungen, i))->fehler->text;
            fprintf(stderr, "%s: %.*s\n", exe_pfad, (int)text.größe, text.daten);
        }
        return false;
    }

    const char* args[] = { exe_pfad };
    w32 ok = bis_bs_prozess_ausführen(bs, args, 1, exit_code_erg, ausgabe_puffer, ausgabe_größe, NULL);
    bis_bs_datei_löschen(bs, bis_text((char*)exe_pfad));
    if (ok && ausgabe_puffer != NULL)
    {
        qs_x64_zeilenenden_normalisieren(ausgabe_puffer);
    }
    return ok;
}

// Simuliert eine Installation ohne Quellverzeichnis: q/rt/sss_rt.c ist nicht vorhanden
static w32
qs_x64_datei_existiert_nie(BIS_text_t dateiname)
{
    (void)dateiname;
    return false;
}

Prüfung_Ergebnis
x64_prüfer_eingebettete_laufzeit_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiExistiert = qs_x64_datei_existiert_nie;

    // Der Überlauf prüft zugleich eine Meldung mit Umlaut aus der eingebetteten Laufzeit
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("eingebettet.sss"),
        bis_text(
            "P || schablone { x | G32. y | D64. t | Text. }\n"
            "Ausführen || () { p | P = { /x = 42; /y = 2,5; /t = »a\\nb« }. #ausgabe p "
            "m | G32 = 2147483647. m = m + 1. #ausgabe m }"),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR für die eingebettete Laufzeit fehlt");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_eingebettet.exe";
#else
    const char* exe = "e/qs_x64_eingebettet";
#endif
    g32 exit_code = 0;
    char ausgabe_puffer[1024] = {0};
    w32 ok = qs_x64_nativ_bauen_und_ausführen(
        &sp, &bs, modul, exe, &exit_code, ausgabe_puffer, (g64)sizeof(ausgabe_puffer));
    TEST_ANNAHME(ok, "Verknüpfen mit eingebetteter Laufzeit fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, exit_code, "Überlauf muss mit Rückgabewert 1 enden");
    TEST_ANNAHME(strstr(ausgabe_puffer, "{ /x = 42; /y = 2,5; /t = »a\\nb« }") != NULL, "Ausgabe der eingebetteten Laufzeit fehlt");
    TEST_ANNAHME(strstr(ausgabe_puffer, "Ganzzahl-Überlauf") != NULL, "Meldung mit Umlaut fehlt");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

static g32 qs_x64_prozesse;

static BIS_BETRIEBSSYSTEM_PROZESS_AUSFÜHREN(qs_x64_prozess_zählen)
{
    ++qs_x64_prozesse;
    return bis_bs().ProzessAusführen(
        argumente, anzahl, rückgabe_code_erg, ausgabe_puffer, ausgabe_größe, ausgabe_länge_erg);
}

static void
qs_x64_laufzeit_löschen(const char* name, w32 ist_verzeichnis, void* kontext)
{
    if (!ist_verzeichnis && strncmp(name, "sss_rt_", 7) == 0)
    {
        char pfad[2048];
        snprintf(pfad, sizeof(pfad), "%s/%s", (const char*)kontext, name);
        BIS_betriebssystem_t bs = bis_bs();
        bis_bs_datei_löschen(&bs, bis_text(pfad));
    }
}

static void
qs_x64_umgebung_setzen(const char* name, const char* inhalt)
{
#if defined(_WIN32) || defined(WIN32)
    _putenv_s(name, inhalt);
#else
    setenv(name, inhalt, 1);
#endif
}

// Clang läuft beim ersten Verknüpfen zweimal, danach nur noch zum Verknüpfen. Ohne nutzbaren
// Zwischenspeicher übersetzt es die Laufzeit jedes Mal mit.
Prüfung_Ergebnis
x64_prüfer_laufzeit_zwischenspeicher_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    bs.ProzessAusführen = qs_x64_prozess_zählen;

    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("zwischenspeicher.sss"), bis_text("Ausführen || () { #ausgabe 7 }"),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    SPF_x64_artefakt_t* art = (SPF_x64_artefakt_t*)spf_x64_backend().Übersetzen(&sp, modul, spf_diagnostik(&sp));
    TEST_ANNAHME(art != NULL, "Übersetzen fehlgeschlagen");

#if defined(_WIN32) || defined(WIN32)
    const char* variable = "LOCALAPPDATA";
    const char* unterordner = "/e"; // die Umgebung nennt einen Ordner, den es schon gibt
    const char* exe = "e/qs_x64_zwischenspeicher.exe";
#else
    const char* variable = "XDG_CACHE_HOME";
    const char* unterordner = "/e/qs_x64_zwischenspeicher_ordner";
    const char* exe = "e/qs_x64_zwischenspeicher";
#endif
    char vorher[2048] = {0};
    w32 war_gesetzt = getenv(variable) != NULL;
    snprintf(vorher, sizeof(vorher), "%s", war_gesetzt ? getenv(variable) : "");
    char basis[2048];
    TEST_ANNAHME(bis_bs_arbeitsverzeichnis(basis, 1024), "Arbeitsverzeichnis fehlt");
    strcat(basis, unterordner);
    qs_x64_umgebung_setzen(variable, basis);

    char ordner[2048] = {0};
    w32 hat_ordner = bis_bs_zwischenspeicher_verzeichnis(ordner, (g64)sizeof(ordner));
    w32 im_projekt = hat_ordner && strncmp(ordner, basis, strlen(basis)) == 0;
    if (im_projekt)
    {
        bis_bs_verzeichnis_auflisten(ordner, qs_x64_laufzeit_löschen, ordner);
    }

    // kalt, warm, dann ohne Zwischenspeicher
    g32 prozesse[3] = {0};
    w32 gelungen[3] = {0};
    for (g32 i = 0; i < 3 && im_projekt; ++i)
    {
        if (i == 2)
        {
#if defined(_WIN32) || defined(WIN32)
            qs_x64_umgebung_setzen(variable, "Q:/gibt/es/nicht");
#else
            qs_x64_umgebung_setzen(variable, "/proc/gibt/es/nicht");
#endif
        }
        qs_x64_prozesse = 0;
        w32 verknüpft = spf_x64_verknüpfen(&sp, &bs, art, bis_text((char*)exe), spf_diagnostik(&sp));
        prozesse[i] = qs_x64_prozesse;

        const char* args[] = { exe };
        char ausgabe[256] = {0};
        g32 code = -1;
        gelungen[i] = verknüpft &&
            bis_bs_prozess_ausführen(&bs, args, 1, &code, ausgabe, (g64)sizeof(ausgabe), NULL) &&
            code == 0 && strstr(ausgabe, "7") != NULL;
        bis_bs_datei_löschen(&bs, bis_text((char*)exe));
    }

#if !defined(_WIN32) && !defined(WIN32)
    if (!war_gesetzt)
    {
        unsetenv(variable);
    }
    else
#endif
    {
        qs_x64_umgebung_setzen(variable, vorher);
    }

    TEST_ANNAHME(im_projekt, "Zwischenspeicher muss der Umgebung folgen");
    TEST_ANNAHME(gelungen[0], "Verknüpfen mit leerem Zwischenspeicher fehlgeschlagen");
    TEST_ANNAHME_GL_G32(2, prozesse[0], "Beim ersten Mal wird die Laufzeit einzeln übersetzt");
    TEST_ANNAHME(gelungen[1], "Verknüpfen mit gespeicherter Laufzeit fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, prozesse[1], "Die gespeicherte Laufzeit darf nicht neu übersetzt werden");
    TEST_ANNAHME(gelungen[2], "Verknüpfen ohne Zwischenspeicher fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, prozesse[2], "Ohne Zwischenspeicher übersetzt und verknüpft ein Aufruf");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Ordnung auf Texten: VM, q/rt/sss_rt.c und eingebettete Laufzeit liefern dasselbe (sss-kwu)
Prüfung_Ergebnis
x64_prüfer_text_ordnung_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    // Bitmaske: 1 '<', 2 '<=', 4 '>', 8 '>='; der Rückgabewert zählt die Abweichungen
    const char* quelle =
        "P || schablone { n | Text. }\n"
        "K || (a | Text; b | Text) -> G32 {\n"
        "    m | G32 = 0.\n"
        "    wenn a < b { m += 1. }\n"
        "    wenn a <= b { m += 2. }\n"
        "    wenn a > b { m += 4. }\n"
        "    wenn a >= b { m += 8. }\n"
        "    ergo m.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    p | P.\n"
        "    f | G32 = 0.\n"
        "    wenn K(»a«; »b«) != 3 { f += 1. }\n"
        "    wenn K(»b«; »a«) != 12 { f += 1. }\n"
        "    wenn K(»a«; »a«) != 10 { f += 1. }\n"
        "    wenn K(»a«; »ab«) != 3 { f += 1. }\n"
        "    wenn K(»ab«; »a«) != 12 { f += 1. }\n"
        "    wenn K(»Z«; »a«) != 3 { f += 1. }\n"
        "    wenn K(»z«; »ä«) != 3 { f += 1. }\n"
        "    wenn K(»«; »a«) != 3 { f += 1. }\n"
        "    wenn K(p/n; »«) != 10 { f += 1. }\n"
        // Nullbytes gehören zum Text und zählen mit (sss-1tw)
        "    wenn »ab\\0cd«/länge != 5 { f += 1. }\n"
        "    wenn K(»ab\\0cd«; »ab\\0ce«) != 3 { f += 1. }\n"
        "    wenn K(»a\\0«; »a«) != 12 { f += 1. }\n"
        "    wenn K(»\\0a«; »\\0b«) != 3 { f += 1. }\n"
        "    ergo f.\n"
        "}\n";

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_text_ordnung.exe";
#else
    const char* exe = "e/qs_x64_text_ordnung";
#endif
    for (g32 eingebettet = 0; eingebettet < 2; ++eingebettet)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        BIS_betriebssystem_t bs = schöpfer->bs;
        if (eingebettet)
        {
            bs.DateiExistiert = qs_x64_datei_existiert_nie;
        }
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_x64_text_ordnung.sss"),
            bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2);
        TEST_ANNAHME(modul != NULL, "Programm muss übersetzen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME(vm_prog != NULL, "VM-Übersetzung fehlgeschlagen");
        SPF_backend_optionen_t opt = {0};
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        TEST_ANNAHME(vm_erg.erfolgreich, "VM-Ausführung fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, (g32)vm_erg.rückgabe_ganz, "Text-Ordnung in der VM falsch");

        g32 exit_code = -1;
        char ausgabe_puffer[1024] = {0};
        w32 ok = qs_x64_nativ_bauen_und_ausführen(
            &sp, &bs, modul, exe, &exit_code, ausgabe_puffer, (g64)sizeof(ausgabe_puffer));
        TEST_ANNAHME(ok, "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, exit_code, "Text-Ordnung nativ falsch");
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_schleifen_speicher_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_betriebssystem_t bs = schöpfer->bs;
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_schleife.exe";
#else
    const char* exe = "e/qs_x64_schleife";
#endif
    const SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 i = 0; i < 2; ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_x64_schleife.sss"),
            bis_text((char*)qs_schleifen_speicher_programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "Programm muss übersetzen");
        g32 exit_code = 0;
        char ausgabe_puffer[1024] = {0};
        w32 ok = qs_x64_nativ_bauen_und_ausführen(
            &sp, &bs, modul, exe, &exit_code, ausgabe_puffer, (g64)sizeof(ausgabe_puffer));
        TEST_ANNAHME(ok, "Natives Programm muss bauen und laufen");
        TEST_ANNAHME_GL_G32(42, exit_code, "Schleife darf den Stapel nicht erschöpfen");
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_kodierer_und_marken_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    (void)schöpfer;

    SPF_x64_kodierer_t* kod = spf_x64_kodierer_erstellen(&sp);
    spf_x64_kodierer_init(&sp, kod);

    // 1. push rbp (0x55), mov rbp, rsp (48 89 E5), ret (C3)
    spf_x64_push(kod, SPF_X64_RBP);
    spf_x64_mov_rr(kod, SPF_X64_RBP, SPF_X64_RSP);
    spf_x64_ret(kod);
    TEST_ANNAHME_GL_G32(5, (g32)spf_x64_kod_position(kod), "Prolog+Ret muss 5 Bytes sein");
    TEST_ANNAHME_GL_G32(0x55, bis_sf_wert(&kod->bytes, 0), "push rbp = 0x55");
    TEST_ANNAHME_GL_G32(0x48, bis_sf_wert(&kod->bytes, 1), "REX.W = 0x48");
    TEST_ANNAHME_GL_G32(0x89, bis_sf_wert(&kod->bytes, 2), "mov r/m64, r64 = 0x89");
    TEST_ANNAHME_GL_G32(0xE5, bis_sf_wert(&kod->bytes, 3), "ModRM(3, rsp, rbp) = 0xE5");
    TEST_ANNAHME_GL_G32(0xC3, bis_sf_wert(&kod->bytes, 4), "ret = 0xC3");

    // 2. REX-Pflicht für 8-Bit-Register >= 4 (SIL = 6): setcc_r8(E, RSI) -> 40 0F 94 C6
    n32 pos_set = spf_x64_kod_position(kod);
    spf_x64_setcc_r8(kod, SPF_X64_BED_E, SPF_X64_RSI);
    TEST_ANNAHME_GL_G32(0x40, bis_sf_wert(&kod->bytes, pos_set + 0), "REX 0x40 für SIL erforderlich");
    TEST_ANNAHME_GL_G32(0x0F, bis_sf_wert(&kod->bytes, pos_set + 1), "setcc 0x0F");
    TEST_ANNAHME_GL_G32(0x94, bis_sf_wert(&kod->bytes, pos_set + 2), "sete = 0x94");
    TEST_ANNAHME_GL_G32(0xC6, bis_sf_wert(&kod->bytes, pos_set + 3), "ModRM für SIL = 0xC6");

    // CMOV mit Registern aus beiden Hälften (cmovl r9, rax -> 4C 0F 4C C8) und eine 0, die die Flags nicht anfasst
    n32 pos_cmov = spf_x64_kod_position(kod);
    spf_x64_cmovcc_rr(kod, SPF_X64_BED_L, SPF_X64_R9, SPF_X64_RAX);
    spf_x64_null_ohne_flags(kod, SPF_X64_R10);
    static const n8 soll_cmov[] = { 0x4C, 0x0F, 0x4C, 0xC8, 0x41, 0xBA, 0, 0, 0, 0 };
    for (n32 i = 0; i < sizeof(soll_cmov); ++i)
    {
        TEST_ANNAHME_GL_G32(soll_cmov[i], bis_sf_wert(&kod->bytes, pos_cmov + i), "cmovl r9, rax; mov r10d, 0");
    }

    // 3. Vorwärts- und Rückwärts-Sprungmarken auflösen
    spf_x64_kod_marken_zurücksetzen(kod);
    g32 m_ziel = spf_x64_kod_marke_neu(kod);
    g32 m_anfang = spf_x64_kod_marke_neu(kod);
    spf_x64_kod_marke_setzen(kod, m_anfang);
    n32 jmp_pos = spf_x64_kod_position(kod);
    spf_x64_jmp_marke(kod, m_ziel); // 5 Bytes (E9 disp32)
    spf_x64_nop(kod);
    spf_x64_nop(kod);
    spf_x64_kod_marke_setzen(kod, m_ziel);
    spf_x64_jcc_marke(kod, SPF_X64_BED_NE, m_anfang);
    TEST_ANNAHME(spf_x64_kod_marken_auflösen(kod), "Markenauflösung fehlgeschlagen");
    // Relativer Versatz für Vorwärtssprung über 2 NOPs = +2
    TEST_ANNAHME_GL_G32(2, bis_sf_wert(&kod->bytes, jmp_pos + 1), "Vorwärts-Sprungversatz muss +2 sein");

    // 4. Befehle des JIT, verglichen mit der Ausgabe von clang
    kod = spf_x64_kodierer_erstellen(&sp);
    spf_x64_kodierer_init(&sp, kod);
    spf_x64_alu_ri32(kod, true, SPF_X64_ALU_CMP, SPF_X64_R12, 1000);           // cmp r12, 1000
    spf_x64_cmp_rm64(kod, SPF_X64_RCX, SPF_X64_R13, 0);                        // cmp rcx, [r13]
    spf_x64_imul_rri32(kod, SPF_X64_R9, SPF_X64_RBX, 1000);                    // imul r9, rbx, 1000
    spf_x64_shl_r64_imm8(kod, SPF_X64_R8, 5);                                  // shl r8, 5
    spf_x64_sar_r64_imm8(kod, SPF_X64_RSI, 5);                                 // sar rsi, 5
    spf_x64_div_r32(kod, SPF_X64_R9);                                          // div r9d
    spf_x64_mov_mi32(kod, true, SPF_X64_R12, 1000, -1);                        // mov qword [r12 + 1000], -1
    spf_x64_mov_mi32(kod, false, SPF_X64_R15, 1000, 7);                        // mov dword [r15 + 1000], 7
    spf_x64_lea_rmi(kod, SPF_X64_RAX, SPF_X64_R13, SPF_X64_R9, 8, 1000);       // lea rax, [r13 + r9 * 8 + 1000]
    spf_x64_jmp_r64(kod, SPF_X64_R11);                                         // jmp r11
    spf_x64_jmp_m64(kod, SPF_X64_RDX, 1000);                                   // jmp [rdx + 1000]
    spf_x64_movaps_xx(kod, SPF_X64_XMM9, SPF_X64_XMM2);                        // movaps xmm9, xmm2
    spf_x64_movups_xm(kod, SPF_X64_XMM8, SPF_X64_R14, 1000);                   // movups xmm8, [r14 + 1000]
    spf_x64_movups_mx(kod, SPF_X64_RSP, 1000, SPF_X64_XMM1);                   // movups [rsp + 1000], xmm1
    spf_x64_sqrtsd(kod, SPF_X64_XMM10, SPF_X64_XMM3);                          // sqrtsd xmm10, xmm3
    static const n8 erwartet[] = {
        0x49, 0x81, 0xFC, 0xE8, 0x03, 0x00, 0x00,
        0x49, 0x3B, 0x4D, 0x00,
        0x4C, 0x69, 0xCB, 0xE8, 0x03, 0x00, 0x00,
        0x49, 0xC1, 0xE0, 0x05,
        0x48, 0xC1, 0xFE, 0x05,
        0x41, 0xF7, 0xF1,
        0x49, 0xC7, 0x84, 0x24, 0xE8, 0x03, 0x00, 0x00, 0xFF, 0xFF, 0xFF, 0xFF,
        0x41, 0xC7, 0x87, 0xE8, 0x03, 0x00, 0x00, 0x07, 0x00, 0x00, 0x00,
        0x4B, 0x8D, 0x84, 0xCD, 0xE8, 0x03, 0x00, 0x00,
        0x41, 0xFF, 0xE3,
        0xFF, 0xA2, 0xE8, 0x03, 0x00, 0x00,
        0x44, 0x0F, 0x28, 0xCA,
        0x45, 0x0F, 0x10, 0x86, 0xE8, 0x03, 0x00, 0x00,
        0x0F, 0x11, 0x8C, 0x24, 0xE8, 0x03, 0x00, 0x00,
        0xF2, 0x44, 0x0F, 0x51, 0xD3,
    };
    TEST_ANNAHME_GL_G32((g32)sizeof(erwartet), (g32)spf_x64_kod_position(kod), "Länge der JIT-Befehle");
    for (n64 i = 0; i < sizeof(erwartet); ++i)
    {
        TEST_ANNAHME_GL_G32(erwartet[i], bis_sf_wert(&kod->bytes, i), "Bytes der JIT-Befehle");
    }

    // 5. Festdaten hinter dem Code: Der Abstand zählt ab dem Ende des Befehls, auch hinter einem Direktwert
    kod = spf_x64_kodierer_erstellen(&sp);
    spf_x64_kodierer_init(&sp, kod);
    g32 fest = spf_x64_kod_marke_neu(kod);
    spf_x64_vek_marke(kod, SPF_X64_VEK_PXOR, SPF_X64_XMM9, fest, -1);     // pxor xmm9, [rip + 23]
    spf_x64_vek_marke(kod, SPF_X64_VEK_PSHUFD, SPF_X64_XMM1, fest, 0x1B); // pshufd xmm1, [rip + 14], 27
    spf_x64_kod_festdaten(kod, 0x0807060504030201ULL, 0x1817161514131211ULL, fest);
    TEST_ANNAHME(spf_x64_kod_marken_auflösen(kod), "Marke der Festdaten");
    static const n8 mit_festdaten[] = {
        0x66, 0x44, 0x0F, 0xEF, 0x0D, 0x17, 0x00, 0x00, 0x00,
        0x66, 0x0F, 0x70, 0x0D, 0x0E, 0x00, 0x00, 0x00, 0x1B,
        0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC, 0xCC,
        0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18,
    };
    TEST_ANNAHME_GL_G32((g32)sizeof(mit_festdaten), (g32)spf_x64_kod_position(kod), "Länge mit Festdaten");
    for (n64 i = 0; i < sizeof(mit_festdaten); ++i)
    {
        TEST_ANNAHME_GL_G32(mit_festdaten[i], bis_sf_wert(&kod->bytes, i), "Bytes mit Festdaten");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// `abstand` Bytes zwischen den beiden Sprüngen und ihren Zielen: bis 127 vorwärts und -128 rückwärts reicht ein Byte
static w32
qs_x64_sprung_ist_kurz(BIS_speicher_t* sp, g32 abstand, w32 rückwärts)
{
    SPF_x64_kodierer_t* kod = spf_x64_kodierer_erstellen(sp);
    spf_x64_kodierer_init(sp, kod);
    g32 marke = spf_x64_kod_marke_neu(kod);
    if (rückwärts) spf_x64_kod_marke_setzen(kod, marke);
    else           spf_x64_jcc_marke(kod, SPF_X64_BED_E, marke);
    for (g32 i = 0; i < abstand; ++i)
    {
        spf_x64_nop(kod);
    }
    if (rückwärts) spf_x64_jmp_marke(kod, marke);
    else           spf_x64_kod_marke_setzen(kod, marke);
    spf_x64_kod_sprünge_kürzen(kod);
    if (!spf_x64_kod_marken_auflösen(kod) || spf_x64_kod_position(kod) != (n32)abstand + 2)
    {
        return false;
    }
    n64 kopf = rückwärts ? (n64)abstand : 0;
    return bis_sf_wert(&kod->bytes, kopf) == (rückwärts ? 0xEB : 0x74) &&
           (g8)bis_sf_wert(&kod->bytes, kopf + 1) == (rückwärts ? -(abstand + 2) : abstand);
}

Prüfung_Ergebnis
x64_prüfer_kurze_sprünge_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    (void)schöpfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    TEST_ANNAHME(qs_x64_sprung_ist_kurz(&sp, 0, false), "Sprung auf den nächsten Befehl");
    TEST_ANNAHME(qs_x64_sprung_ist_kurz(&sp, 127, false), "+127 passt in ein Byte");
    TEST_ANNAHME(!qs_x64_sprung_ist_kurz(&sp, 128, false), "+128 passt nicht in ein Byte");
    TEST_ANNAHME(qs_x64_sprung_ist_kurz(&sp, 126, true), "-128 passt in ein Byte");
    TEST_ANNAHME(!qs_x64_sprung_ist_kurz(&sp, 127, true), "-129 passt nicht in ein Byte");

    // Der äußere Sprung passt erst, wenn der innere kurz ist; dahinter rücken Aufruf und Stellen nach
    SPF_x64_kodierer_t* kod = spf_x64_kodierer_erstellen(&sp);
    spf_x64_kodierer_init(&sp, kod);
    g32 ende = spf_x64_kod_marke_neu(kod);
    spf_x64_jcc_marke(kod, SPF_X64_BED_NE, ende); // 6 Bytes, gekürzt 2
    spf_x64_jmp_marke(kod, ende);                 // 5 Bytes, gekürzt 2
    for (g32 i = 0; i < 120; ++i)
    {
        spf_x64_nop(kod);
    }
    spf_x64_call_relok(kod, bis_text("ziel")); // 5 Bytes
    spf_x64_kod_marke_setzen(kod, ende);
    spf_x64_ret(kod);
    n32 alt = spf_x64_kod_position(kod);
    n32 alt_relok = bis_sf_element(&kod->reloks, 0)->versatz;
    spf_x64_kod_sprünge_kürzen(kod);
    TEST_ANNAHME(spf_x64_kod_marken_auflösen(kod), "Marken nach dem Kürzen");
    TEST_ANNAHME_GL_G32((g32)alt - 7, (g32)spf_x64_kod_position(kod), "Beide Sprünge müssen kurz werden");
    TEST_ANNAHME_GL_G32((g32)alt_relok - 7, (g32)bis_sf_element(&kod->reloks, 0)->versatz, "Relokation rückt nach");
    TEST_ANNAHME_GL_G32((g32)alt - 7, (g32)spf_x64_kod_neue_stelle(kod, alt), "Stelle hinter beiden Sprüngen");
    TEST_ANNAHME_GL_G32(2, (g32)spf_x64_kod_neue_stelle(kod, 6), "Stelle zwischen den Sprüngen");
    TEST_ANNAHME_GL_G32(127, bis_sf_wert(&kod->bytes, 1), "Weite des äußeren Sprungs");
    TEST_ANNAHME_GL_G32(125, bis_sf_wert(&kod->bytes, 3), "Weite des inneren Sprungs");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Eine Schleife aus `rumpf` NOPs und dem Rücksprung (gekürzt 2 Bytes) hinter `davor` Bytes; liefert die Füllung.
// `höchstens` 0: wie im nativen Backend
static g32
qs_x64_schleife_füllung_bis(BIS_speicher_t* sp, g32 davor, g32 rumpf, n32 höchstens)
{
    SPF_x64_kodierer_t* kod = spf_x64_kodierer_erstellen(sp);
    spf_x64_kodierer_init(sp, kod);
    kod->ausrichten_höchstens = höchstens;
    g32 kopf = spf_x64_kod_marke_neu(kod);
    for (g32 i = 0; i < davor; ++i) spf_x64_ret(kod);
    n32 von = spf_x64_kod_position(kod);
    spf_x64_kod_marke_setzen(kod, kopf);
    for (g32 i = 0; i < rumpf; ++i) spf_x64_ret(kod);
    spf_x64_jmp_marke(kod, kopf);
    spf_x64_kod_schleife_ausrichten(kod, von, spf_x64_kod_position(kod));
    spf_x64_kod_sprünge_kürzen(kod);
    if (!spf_x64_kod_marken_auflösen(kod))
    {
        return -1;
    }
    g32 füllung = (g32)spf_x64_kod_position(kod) - davor - rumpf - 2;
    for (g32 i = 0; i < davor + füllung + rumpf; ++i)
    {
        w32 ist_füllung = i >= davor && i < davor + füllung;
        if ((bis_sf_wert(&kod->bytes, (n64)i) == 0xC3) == ist_füllung)
        {
            return -2; // Code der Schleife verschoben oder überschrieben
        }
    }
    g8 weite = (g8)bis_sf_wert(&kod->bytes, (n64)spf_x64_kod_position(kod) - 1);
    return weite == -(rumpf + 2) ? füllung : -3;
}

static g32
qs_x64_schleife_füllung(BIS_speicher_t* sp, g32 davor, g32 rumpf)
{
    return qs_x64_schleife_füllung_bis(sp, davor, rumpf, 0);
}

Prüfung_Ergebnis
x64_prüfer_schleifen_ausrichten_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    (void)schöpfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    TEST_ANNAHME_GL_G32(0, qs_x64_schleife_füllung(&sp, 0, 62), "Am Anfang einer Zeile");
    TEST_ANNAHME_GL_G32(0, qs_x64_schleife_füllung(&sp, 44, 18), "Endet genau mit der Zeile");
    TEST_ANNAHME_GL_G32(20, qs_x64_schleife_füllung(&sp, 44, 19), "Ragt ein Byte in die nächste Zeile");
    TEST_ANNAHME_GL_G32(63, qs_x64_schleife_füllung(&sp, 1, 62), "Eine volle Zeile, größte Füllung");
    TEST_ANNAHME_GL_G32(0, qs_x64_schleife_füllung(&sp, 1, 63), "Zu lang für eine Zeile");
    for (g32 davor = 1; davor <= 64; ++davor)
    {
        g32 füllung = qs_x64_schleife_füllung(&sp, davor, 38);
        TEST_ANNAHME_GL_G32(davor > 24 && davor < 64 ? 64 - davor : 0, füllung, "Jede Länge der Füllung");
    }

    // Längere Schleifen richtet nur der JIT aus: so wenige Zeilen wie möglich, vorn und hinten gleich viel Platz
    for (g32 davor = 0; davor < 64; ++davor)
    {
        g32 füllung = qs_x64_schleife_füllung_bis(&sp, davor, 98, 512);
        TEST_ANNAHME_GL_G32(davor <= 28 ? 0 : 78 - davor, füllung, "100 Bytes in zwei Zeilen");
        füllung = qs_x64_schleife_füllung_bis(&sp, davor, 64, 512);
        TEST_ANNAHME_GL_G32(
            davor >= 15 && davor <= 47 ? 0 : (31 + 64 - davor) % 64, füllung, "66 Bytes nicht dicht am Rand");
        füllung = qs_x64_schleife_füllung_bis(&sp, davor, 126, 512);
        TEST_ANNAHME_GL_G32((64 - davor) % 64, füllung, "Zwei ganz volle Zeilen");
        TEST_ANNAHME_GL_G32(0, qs_x64_schleife_füllung_bis(&sp, davor, 98, 99), "Ein Byte länger als erlaubt");
        TEST_ANNAHME_GL_G32(qs_x64_schleife_füllung(&sp, davor, 38), qs_x64_schleife_füllung_bis(&sp, davor, 38, 512),
            "Kurze Schleifen wie im nativen Backend");
    }

    // Zwei Schleifen, ein Sprung gleich vor der ersten, einer über beide und dahinter ein Aufruf. Ohne die
    // Füllungen wäre der weite Sprung kurz
    SPF_x64_kodierer_t* kod = spf_x64_kodierer_erstellen(&sp);
    spf_x64_kodierer_init(&sp, kod);
    g32 ende = spf_x64_kod_marke_neu(kod);
    g32 köpfe[2] = { spf_x64_kod_marke_neu(kod), spf_x64_kod_marke_neu(kod) };
    n32 von[2];
    n32 bis[2];
    for (g32 i = 0; i < 40; ++i) spf_x64_ret(kod);
    spf_x64_jcc_marke(kod, SPF_X64_BED_E, ende); // 40, bleibt 6 Bytes
    spf_x64_jmp_marke(kod, köpfe[0]);            // 46, wird 2
    for (g32 s = 0; s < 2; ++s)
    {
        von[s] = spf_x64_kod_position(kod);
        spf_x64_kod_marke_setzen(kod, köpfe[s]);
        for (g32 i = 0; i < 40; ++i) spf_x64_ret(kod);
        spf_x64_jcc_marke(kod, SPF_X64_BED_NE, köpfe[s]);
        bis[s] = spf_x64_kod_position(kod);
        spf_x64_kod_schleife_ausrichten(kod, von[s], bis[s]);
    }
    spf_x64_call_relok(kod, bis_text("ziel"));
    for (g32 i = 0; i < 10; ++i) spf_x64_ret(kod);
    spf_x64_kod_marke_setzen(kod, ende);
    n32 relok = bis_sf_element(&kod->reloks, 0)->versatz;
    spf_x64_kod_sprünge_kürzen(kod);
    TEST_ANNAHME(spf_x64_kod_marken_auflösen(kod), "Marken nach dem Ausrichten");
    TEST_ANNAHME_GL_G32(64, (g32)spf_x64_kod_neue_stelle(kod, von[0]), "Erste Schleife am Zeilenanfang");
    TEST_ANNAHME_GL_G32(128, (g32)spf_x64_kod_neue_stelle(kod, von[1]), "Zweite Schleife am Zeilenanfang");
    TEST_ANNAHME_GL_G32(170, (g32)spf_x64_kod_neue_stelle(kod, bis[1]), "Hinter der zweiten Schleife");
    TEST_ANNAHME_GL_G32(171, (g32)bis_sf_element(&kod->reloks, 0)->versatz, "Relokation rückt nach");
    TEST_ANNAHME_GL_G32(171, (g32)spf_x64_kod_neue_stelle(kod, relok), "Stelle der Relokation");
    TEST_ANNAHME_GL_G32(0x0F, bis_sf_wert(&kod->bytes, 40), "Die Füllungen machen den weiten Sprung lang");
    TEST_ANNAHME_GL_G32(185 - 46, bis_sf_wert(&kod->bytes, 42), "Weite des langen Sprungs");
    TEST_ANNAHME_GL_G32(0xEB, bis_sf_wert(&kod->bytes, 46), "Sprung gleich vor der Füllung");
    TEST_ANNAHME_GL_G32(64 - 48, bis_sf_wert(&kod->bytes, 47), "Er springt über sie hinweg");
    TEST_ANNAHME_GL_G32(0x75, bis_sf_wert(&kod->bytes, 128 + 40), "Rücksprung der zweiten Schleife");
    TEST_ANNAHME_GL_G32(-42, (g8)bis_sf_wert(&kod->bytes, 128 + 41), "Weite des Rücksprungs");
    TEST_ANNAHME_GL_G32(185, (g32)spf_x64_kod_position(kod), "Länge des Codes");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Die Blöcke jeder innersten Schleife müssen hintereinander stehen, auch wenn ein Weg aus ihr herausführt
Prüfung_Ergebnis
x64_prüfer_schleifen_beisammen_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* quelle =
        "Finde || (f | []G64; x | G64) -> G64\n"
        "{\n"
        "    für i | 0..f/länge\n"
        "    {\n"
        "        wenn f[i] == x { ergo f[i] * 2. }\n"
        "        wenn f[i] == x + 1 { raus. }\n"
        "        für j | 0..i { wenn f[j] > x { ergo f[j]. } wenn f[j] == 7 { raus. } }\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n"
        "Ausführen || () -> G32 { f | [4]G64 = { 1; 2; 3; 4 }. ergo G32(Finde(f[..]; 3)). }\n";
    for (g32 stufe = 0; stufe < 2; ++stufe)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("beisammen_test.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_RELEASE_SCHNELL, stufe == 0 ? SPF_OPT_STUFE_O0 : SPF_OPT_STUFE_O2);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul für die Anordnung fehlgeschlagen");
        SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Finde"));
        TEST_ANNAHME_IST_NICHT_NULL(r, "Routine Finde nicht gefunden");
        SPF_x64_routine_bau_t rb = {
            .routine = r, .aw = spf_x64_auswahl_berechnen(&sp, modul, r, true) };
        const g32* innerste = rb.aw->innerste_schleife;
        g32 anzahl = (g32)bis_sf_anzahl(&r->blöcke);
        n8* fertig = (n8*)sp.Anfordern(&sp, (g64)anzahl);
        g32* offen = (g32*)sp.Anfordern(&sp, (g64)anzahl * (g64)sizeof(g32));
        memset(fertig, 0, (size_t)anzahl);
        memset(offen, 0, (size_t)anzahl * sizeof(g32));
        g32 in_schleifen = 0;
        for (g32 b = 0; b < anzahl; ++b)
        {
            if (innerste[b] >= 0) { offen[innerste[b]] += 1; in_schleifen += 1; }
        }
        TEST_ANNAHME(in_schleifen >= 2, "Die innere Schleife hat mehrere Blöcke");
        g32 ausgegeben = 0;
        for (g32 block = 0; block >= 0;)
        {
            TEST_ANNAHME(!fertig[block], "Jeder Block steht nur einmal da");
            fertig[block] = 1;
            ausgegeben += 1;
            g32 erster = 0;
            while (erster < anzahl && fertig[erster]) erster += 1;
            g32 kopf = innerste[block];
            if (kopf >= 0) offen[kopf] -= 1;
            g32 folgender = x64_folgenden_wählen(
                &rb, fertig, block, erster < anzahl ? erster : SPF_X64_EPILOG_FOLGT, kopf >= 0 ? offen[kopf] : 0);
            TEST_ANNAHME(kopf < 0 || offen[kopf] == 0 || (folgender >= 0 && innerste[folgender] == kopf),
                "Erst die ganze Schleife, dann der Weg heraus");
            block = folgender;
        }
        TEST_ANNAHME_GL_G32(anzahl, ausgegeben, "Kein Block fehlt");
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Verglichen mit den Bytes, die Clang für denselben Assemblertext erzeugt
Prüfung_Ergebnis
x64_prüfer_speicheroperanden_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    (void)schöpfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_x64_kodierer_t* kod = spf_x64_kodierer_erstellen(&sp);
    spf_x64_kodierer_init(&sp, kod);

    SPF_x64_adresse_t r13 = { .basis = SPF_X64_R13, .index = SPF_X64_REG_KEIN, .skala = 1 };
    SPF_x64_adresse_t r12 = { .basis = SPF_X64_R12, .index = SPF_X64_REG_KEIN, .skala = 1, .disp = 8 };
    SPF_x64_adresse_t feld = { .basis = SPF_X64_RBX, .index = SPF_X64_R9, .skala = 4, .disp = -4 };
    SPF_x64_adresse_t fern = { .basis = SPF_X64_RBP, .index = SPF_X64_RAX, .skala = 8, .disp = 1000 };
    spf_x64_mem(kod, SPF_X64_MEM_LADEN_64, SPF_X64_RAX, r13);          // mov rax, [r13]
    spf_x64_mem(kod, SPF_X64_MEM_LADEN_S32, SPF_X64_R8, feld);         // movsxd r8, dword [rbx+4*r9-4]
    spf_x64_mem(kod, SPF_X64_MEM_LADEN_Z8, SPF_X64_RSI, r12);          // movzx esi, byte [r12+8]
    spf_x64_mem(kod, SPF_X64_MEM_SPEICHERN_8, SPF_X64_RDI, r12);       // mov [r12+8], dil
    spf_x64_mem(kod, SPF_X64_MEM_SPEICHERN_16, SPF_X64_R10, r13);      // mov [r13], r10w
    spf_x64_mem(kod, SPF_X64_MEM_LEA, SPF_X64_R14, fern);              // lea r14, [rbp+8*rax+1000]
    spf_x64_mem(kod, SPF_X64_MEM_MOVSD_LADEN, SPF_X64_XMM9, feld);     // movsd xmm9, [rbx+4*r9-4]
    spf_x64_mem(kod, SPF_X64_MEM_MOVUPS_SPEICHERN, SPF_X64_XMM1, r12); // movups [r12+8], xmm1
    spf_x64_mem_imm(kod, 16, feld, -2);                                // mov word [rbx+4*r9-4], -2
    spf_x64_mem_imm(kod, 64, r13, 7);                                  // mov qword [r13], 7
    spf_x64_cmp_mem8_null(kod, r12);                                   // cmp byte [r12+8], 0
    spf_x64_alu_rm(kod, true, SPF_X64_ALU_CMP, SPF_X64_R11, SPF_X64_RBP, -16);  // cmp r11, [rbp-16]
    spf_x64_alu_rr(kod, false, SPF_X64_ALU_ADD, SPF_X64_RBX, SPF_X64_R8);       // add ebx, r8d
    spf_x64_imul_rri(kod, true, SPF_X64_RCX, SPF_X64_R12, 24);                  // imul rcx, r12, 24
    spf_x64_cdq(kod);
    spf_x64_idiv_r32(kod, SPF_X64_R9);
    spf_x64_sse_xm(kod, SPF_X64_SSE_MULSD, SPF_X64_XMM8, SPF_X64_RBP, -200);    // mulsd xmm8, [rbp-200]
    spf_x64_sse_xx(kod, SPF_X64_SSE_UCOMISD, SPF_X64_XMM0, SPF_X64_XMM12);
    static const n8 erwartet[] = {
        0x49, 0x8B, 0x45, 0x00,
        0x4E, 0x63, 0x44, 0x8B, 0xFC,
        0x41, 0x0F, 0xB6, 0x74, 0x24, 0x08,
        0x41, 0x88, 0x7C, 0x24, 0x08,
        0x66, 0x45, 0x89, 0x55, 0x00,
        0x4C, 0x8D, 0xB4, 0xC5, 0xE8, 0x03, 0x00, 0x00,
        0xF2, 0x46, 0x0F, 0x10, 0x4C, 0x8B, 0xFC,
        0x41, 0x0F, 0x11, 0x4C, 0x24, 0x08,
        0x66, 0x42, 0xC7, 0x44, 0x8B, 0xFC, 0xFE, 0xFF,
        0x49, 0xC7, 0x45, 0x00, 0x07, 0x00, 0x00, 0x00,
        0x41, 0x80, 0x7C, 0x24, 0x08, 0x00,
        0x4C, 0x3B, 0x5D, 0xF0,
        0x44, 0x01, 0xC3,
        0x49, 0x6B, 0xCC, 0x18,
        0x99,
        0x41, 0xF7, 0xF9,
        0xF2, 0x44, 0x0F, 0x59, 0x85, 0x38, 0xFF, 0xFF, 0xFF,
        0x66, 0x41, 0x0F, 0x2E, 0xC4,
    };
    TEST_ANNAHME_GL_G32((g32)sizeof(erwartet), (g32)spf_x64_kod_position(kod), "Länge der Befehle");
    for (n64 i = 0; i < sizeof(erwartet); ++i)
    {
        TEST_ANNAHME_GL_G32(erwartet[i], bis_sf_wert(&kod->bytes, i), "Bytes der Befehle");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Zählt Anweisungen einer Art und wie viele davon keinen eigenen Code bekommen
static void
qs_x64_entfallene_zählen(
    const SPF_x64_auswahl_t* aw, SPF_ir_routine_t* routine, SPF_ir_op_e op, g32* alle, g32* entfallen)
{
    *alle = 0;
    *entfallen = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&routine->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            if (ia->op == op)
            {
                *alle += 1;
                *entfallen += spf_x64_auswahl_entfällt(aw, ia) ? 1 : 0;
            }
        }
    }
}

Prüfung_Ergebnis
x64_prüfer_auswahl_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* quelle =
        "Summe || (werte | []G32; n | G64) -> G64\n"
        "{\n"
        "    s | G64 = 0.\n"
        "    i | G64 = 0.\n"
        "    solange i < n { s = s + G64(werte[i]). i = i + 1. }\n"
        "    ergo s.\n"
        "}\n"
        "Ausführen || () -> G32 { f | [3]G32 = { 1; 2; 3 }. ergo G32(Summe(f[..]; 3)). }\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("auswahl_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul für die Auswahl fehlgeschlagen");
    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Summe"));
    TEST_ANNAHME_IST_NICHT_NULL(r, "Routine Summe nicht gefunden");

    static const SPF_ir_op_e gefaltet[] = {
        SPF_IR_OP_KONST_GANZ, SPF_IR_OP_ADRESSE_INDEX, SPF_IR_OP_KLEINER,
    };
    const SPF_x64_auswahl_t* aw = spf_x64_auswahl_berechnen(&sp, modul, r, true);
    const SPF_x64_auswahl_t* voll = spf_x64_auswahl_berechnen(&sp, modul, r, false);
    for (n64 i = 0; i < sizeof(gefaltet) / sizeof(gefaltet[0]); ++i)
    {
        g32 alle = 0;
        g32 entfallen = 0;
        qs_x64_entfallene_zählen(aw, r, gefaltet[i], &alle, &entfallen);
        TEST_ANNAHME(alle > 0, "Die Anweisung muss vorkommen");
        TEST_ANNAHME_GL_G32(alle, entfallen, "Konstanten, Adressen und Vergleiche gehen im Benutzer auf");
        qs_x64_entfallene_zählen(voll, r, gefaltet[i], &alle, &entfallen);
        TEST_ANNAHME_GL_G32(0, entfallen, "Mit --inspektion behält jede Anweisung ihren Code");
    }

    // Jeder Blockparameter und sein Nachfolger aus der Schleife teilen sich ein Register
    for (g32 z = 0; z < 2; ++z)
    {
        SPF_x64_regalloc_t* ra = spf_x64_regalloc_erstellen(&sp);
        spf_x64_regalloc_berechnen(&sp, ra, r, aw, z == 0 ? SPF_X64_ZIEL_WIN64 : SPF_X64_ZIEL_SYSV);
        g32 geprüft = 0;
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_letztes(&bis_sf_element(&r->blöcke, bi)->anweisungen);
            if ((ia->op != SPF_IR_OP_SPRUNG && ia->op != SPF_IR_OP_VERZWEIGUNG) || (n64)ia->block_dann > bi)
            {
                continue; // führt nicht zurück an den Anfang der Schleife
            }
            SPF_ir_block_t* kopf = bis_sf_element(&r->blöcke, (n64)ia->block_dann);
            for (g32 k = 0; k < ia->arg_anzahl; ++k)
            {
                SPF_x64_wert_ort_t von = ra->orte[bis_sf_wert(&r->aufruf_argumente, (n64)(ia->arg_start + k))];
                SPF_x64_wert_ort_t nach = ra->orte[bis_sf_wert(&kopf->parameter, (n64)k)];
                TEST_ANNAHME_GL_G32((g32)nach.art, (g32)von.art, "Schleifenwert wechselt die Art des Orts");
                TEST_ANNAHME_GL_G32(nach.reg, von.reg, "Schleifenwert braucht eine Kopie");
                geprüft += 1;
            }
        }
        TEST_ANNAHME(geprüft >= 2, "Die Schleife muss zwei Werte weitergeben");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_rahmen_alloka_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* quelle =
        "Paar || schablone { a | G64. b | G64. }\n"
        "Gross || schablone { a | [600]G64. }\n"
        "Nimm || (p | *Paar) -> G64 { wenn p/a > 99 { p/a = 0. ergo Nimm(p). } ergo p/a + p/b. }\n"
        "NimmGross || (p | *Gross) -> G64 { wenn p/a[1] > 99 { p/a[1] = 0. ergo NimmGross(p). } ergo p/a[0]. }\n"
        "Voll || (n | G64) -> G64 { p | Paar = { /a = n; /b = 2 }. ergo Nimm(&p). }\n"
        "Zu_groß || (n | G64) -> G64 { g | Gross. g/a[0] = n. ergo NimmGross(&g). }\n"
        "Schleife || (n | G64) -> G64\n"
        "{\n"
        "    s | G64 = 0.\n"
        "    für i | 0..3 { für j | 0..3 { p | Paar = { /a = n; /b = 2 }. s = s + Nimm(&p). } }\n"
        "    ergo s.\n"
        "}\n"
        "Gib || (p | *Paar) -> *Paar { wenn p/a > 99 { p/a = 0. ergo Gib(p). } ergo p. }\n"
        "Direkt || (n | G64) -> Paar { p | Paar = { /a = n; /b = 2 }. ergo p. }\n"
        "Über_Aufruf || (n | G64) -> Paar { p | Paar = { /a = n; /b = 2 }. ergo *Gib(&p). }\n"
        "Über_Zeiger || (n | G64) -> Paar\n"
        "{\n"
        "    p | Paar = { /a = n; /b = 2 }. q | Paar = { /a = n; /b = 3 }. z | *Paar = &p.\n"
        "    wenn n > 5 { z = &q. }\n"
        "    ergo *z.\n"
        "}\n"
        "Mehrere || (n | G64) -> (a | Paar; b | G64) { p | Paar = { /a = n; /b = 2 }. ergo p; n. }\n"
        "Tafel || schablone { w | [17]G64. }\n"
        "Zu_breit || (n | G64) -> Tafel { t | Tafel. t/w[n] = n. ergo t. }\n"
        "Zu_breit_weiter || (n | G64) -> Tafel { t | Tafel. t/w[n] = n. z | *Tafel = &t. wenn n > 5 { z = z. } ergo *z. }\n"
        "Ruft || (n | G64) -> G64 { ergo Direkt(n)/a. }\n"
        "Halb || (n | G64) -> G64 { wenn n > 99 { ergo Halb(n - 1). } p | Paar. wenn n > 5 { p/a = 1. } sonst { p/b = 2. } ergo Nimm(&p). }\n"
        "Ganz || (n | G64) -> G64\n"
        "{\n"
        "    wenn n > 99 { ergo Ganz(n - 1). }\n"
        "    p | Paar. wenn n > 5 { p/a = n. p/b = 3. } sonst { p/b = 2. p/a = 4. } ergo Nimm(&p).\n"
        "}\n"
        "Teils || (n | G64) -> G64\n"
        "{\n"
        "    wenn n > 99 { ergo Teils(n - 1). }\n"
        "    p | Paar. wenn n > 5 { p/a = n. } sonst { p/b = 2. } s | G64 = p/a. p/a = 1. p/b = 2. ergo s + Nimm(&p).\n"
        "}\n"
        "Teils_andersherum || (n | G64) -> G64\n"
        "{\n"
        "    wenn n > 99 { ergo Teils_andersherum(n - 1). }\n"
        "    p | Paar. wenn n > 5 { p/b = 2. } sonst { p/a = n. } s | G64 = p/a. p/a = 1. p/b = 2. ergo s + Nimm(&p).\n"
        "}\n"
        "Runden || (n | G64) -> G64\n"
        "{\n"
        "    wenn n > 99 { ergo Runden(n - 1). }\n"
        "    p | Paar. s | G64 = 0. für i | 0..n { p/a = 1. wenn i > 2 { s = s + Nimm(&p). } p/b = 2. } ergo s.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    f |= Zu_breit(2)/w[2] + Zu_breit_weiter(2)/w[2] + Ruft(1). wenn f == 0 { ergo 1. }\n"
        "    a |= Direkt(1). b |= Über_Aufruf(1). c |= Über_Zeiger(1). d; e |= Mehrere(1).\n"
        "    ergo G32(Teils(1) + Teils_andersherum(1) + Halb(1) + Ganz(1) + Runden(1) + Voll(1) + Zu_groß(1) + Schleife(1) + a/a + b/a + c/a + d/a + e).\n"
        "}\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("rahmen_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul für ALLOKA im Rahmen fehlgeschlagen");

    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Voll"));
    TEST_ANNAHME_IST_NICHT_NULL(r, "Routine Voll nicht gefunden");
    const SPF_x64_auswahl_t* aw = spf_x64_auswahl_berechnen(&sp, modul, r, true);
    TEST_ANNAHME(!aw->hat_arena_alloka, "Kleine Verbunde brauchen keine Arena");
    TEST_ANNAHME(aw->rahmen_bytes >= 16 && aw->rahmen_bytes % 8 == 0, "Platz im Rahmen");
    g32 ohne_nullen = 0;
    for (g32 v = 0; v < aw->wert_anzahl; ++v)
    {
        TEST_ANNAHME(aw->alloka_versatz[v] < 0 || aw->art[v] == SPF_X64_WERT_RAHMEN, "Die Adresse braucht kein Register");
        ohne_nullen += aw->alloka_versatz[v] >= 0 && !aw->alloka_nullen[v] ? 1 : 0;
    }
    TEST_ANNAHME(ohne_nullen > 0, "Was sofort ganz beschrieben wird, muss niemand nullen");

    // Über Blockgrenzen hinweg zählt jeder Weg, auch der aus einer Schleife zurück
    static const struct { char* name; w32 nullen; } wege[] = {
        { "Halb", true }, { "Ganz", false }, { "Teils", true }, { "Teils_andersherum", true }, { "Runden", true },
    };
    SPF_ir_modul_t* schnell = qs_x64_text_zu_ir(&sp, schöpfer->bs, bis_text("rahmen_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2);
    TEST_ANNAHME_IST_NICHT_NULL(schnell, "IR-Modul für das Nullen fehlgeschlagen");
    for (size_t i = 0; i < sizeof(wege) / sizeof(wege[0]); ++i)
    {
        r = spf_ir_routine_suchen(schnell, bis_text(wege[i].name));
        TEST_ANNAHME_IST_NICHT_NULL(r, wege[i].name);
        aw = spf_x64_auswahl_berechnen(&sp, schnell, r, true);
        g32 plätze = 0;
        for (g32 v = 0; v < aw->wert_anzahl; ++v)
        {
            if (aw->alloka_versatz[v] >= 0)
            {
                plätze += 1;
                TEST_ANNAHME((aw->alloka_nullen[v] != 0) == wege[i].nullen, wege[i].name);
            }
        }
        TEST_ANNAHME_GL_G32(1, plätze, wege[i].name);
    }

    r = spf_ir_routine_suchen(modul, bis_text("Zu_groß"));
    TEST_ANNAHME_IST_NICHT_NULL(r, "Routine Zu_groß nicht gefunden");
    aw = spf_x64_auswahl_berechnen(&sp, modul, r, true);
    TEST_ANNAHME(aw->hat_arena_alloka, "Über SPF_X64_RAHMEN_ALLOKA bleibt die Arena");
    TEST_ANNAHME(aw->rahmen_bytes <= SPF_X64_RAHMEN_ALLOKA, "Der Rahmen hält seine Grenze ein");

    // Kleine Verbunde schreibt die Routine in den Platz des Aufrufers. Größere und mehrere Werte kopiert er erst nach
    // der Rückkehr, dann ist der Rahmen schon frei: Sie müssen in der Arena liegen
    static const struct { const char* name; w32 arena; } rückgaben[] = {
        { "Direkt", false }, { "Über_Aufruf", false }, { "Über_Zeiger", false }, { "Ruft", false },
        { "Zu_breit", true }, { "Zu_breit_weiter", true }, { "Mehrere", true },
    };
    for (g32 stufe = 0; stufe < 2; ++stufe)
    {
        SPF_ir_modul_t* m = stufe == 0 ? modul : qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("rahmen_test.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2);
        TEST_ANNAHME_IST_NICHT_NULL(m, "IR-Modul für Rückgaben fehlgeschlagen");
        for (size_t i = 0; i < sizeof(rückgaben) / sizeof(rückgaben[0]); ++i)
        {
            r = spf_ir_routine_suchen(m, bis_text((char*)rückgaben[i].name));
            if (r == NULL && stufe > 0)
            {
                continue; // eingesetzt
            }
            TEST_ANNAHME_IST_NICHT_NULL(r, "Routine mit Rückgabe nicht gefunden");
            aw = spf_x64_auswahl_berechnen(&sp, m, r, stufe > 0);
            TEST_ANNAHME(aw->hat_arena_alloka == rückgaben[i].arena,
                "Zurückgegebene Verbunde: Platz des Aufrufers oder Arena, nie der eigene Rahmen");
            TEST_ANNAHME((spf_x64_auswahl_rückgabe_platz_von(r) > 0) ==
                (!rückgaben[i].arena && r->rückgabe_typ == SPF_IR_TYP_ZEIGER), "Größe des Platzes");
        }
    }

    r = spf_ir_routine_suchen(modul, bis_text("Schleife"));
    TEST_ANNAHME_IST_NICHT_NULL(r, "Routine Schleife nicht gefunden");
    aw = spf_x64_auswahl_berechnen(&sp, modul, r, true);
    g32 größte = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        größte = aw->schleifentiefe[bi] > größte ? aw->schleifentiefe[bi] : größte;
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);
            TEST_ANNAHME(ia->op != SPF_IR_OP_ALLOKA || aw->schleifentiefe[bi] == 0 || aw->alloka_versatz[ia->ziel] < 0,
                "In einer Schleife bekäme jede Runde denselben Platz");
        }
    }
    TEST_ANNAHME_GL_G32(0, aw->schleifentiefe[0], "Der Einstieg steckt in keiner Schleife");
    TEST_ANNAHME_GL_G32(2, größte, "Zwei verschachtelte Schleifen");
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        g32 kopf = aw->innerste_schleife[bi];
        TEST_ANNAHME((kopf >= 0) == (aw->schleifentiefe[bi] == 2), "Nur die innere Schleife enthält keine weitere");
        TEST_ANNAHME(kopf < 0 || aw->innerste_schleife[kopf] == kopf, "Der Kopf gehört zu seiner Schleife");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_auslagern_nach_tiefe_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    // Zwölf Werte leben über die Schleife hinweg, werden darin aber nicht gebraucht
    const char* quelle =
        "Druck || (n | G64; p | G64) -> G64\n"
        "{\n"
        "    a1 |= p *% 3. a2 |= p *% 5. a3 |= p *% 7. a4 |= p *% 9. a5 |= p *% 11. a6 |= p *% 13.\n"
        "    b1 |= p *% 15. b2 |= p *% 17. b3 |= p *% 19. b4 |= p *% 21. b5 |= p *% 23. b6 |= p *% 25.\n"
        "    s | G64 = 0.\n"
        "    i | G64 = 0.\n"
        "    solange i < n { s = s *% 3 +% i. i = i +% 1. }\n"
        "    ergo s -% a1 -% a2 -% a3 -% a4 -% a5 -% a6 -% b1 -% b2 -% b3 -% b4 -% b5 -% b6.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo G32(Druck(10; 2) % 100). }\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("tiefe_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O1);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul für das Auslagern fehlgeschlagen");
    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Druck"));
    TEST_ANNAHME_IST_NICHT_NULL(r, "Routine Druck nicht gefunden");
    const SPF_x64_auswahl_t* aw = spf_x64_auswahl_berechnen(&sp, modul, r, true);
    for (g32 z = 0; z < 2; ++z)
    {
        SPF_x64_regalloc_t* ra = spf_x64_regalloc_erstellen(&sp);
        spf_x64_regalloc_berechnen(&sp, ra, r, aw, z == 0 ? SPF_X64_ZIEL_WIN64 : SPF_X64_ZIEL_SYSV);
        TEST_ANNAHME(ra->spill_anzahl > 0, "Der Registerdruck muss zum Auslagern zwingen");
        g32 in_schleifen = 0;
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 k = 0; aw->schleifentiefe[bi] > 0 && k < bis_sf_anzahl(&b->parameter); ++k)
            {
                TEST_ANNAHME_GL_G32(SPF_X64_ORT_GPR, (g32)ra->orte[bis_sf_wert(&b->parameter, k)].art,
                    "Schleifenwerte behalten ihr Register");
                in_schleifen += 1;
            }
        }
        TEST_ANNAHME(in_schleifen >= 2, "Die Schleife muss zwei Werte führen");
        w32 neu_belegt = false;
        for (g32 v = 0; v < ra->wert_anzahl; ++v)
        {
            neu_belegt |= ra->orte[v].art == SPF_X64_ORT_GPR &&
                          (ra->orte[v].reg == SPF_X64_RCX || ra->orte[v].reg == SPF_X64_RDX);
        }
        TEST_ANNAHME(neu_belegt, "RCX und RDX tragen Werte, wenn kein Befehl sie braucht");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_linear_scan_regalloc_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    // Programm mit hohem Registerdruck (> 10 gleichzeitig lebende Werte) + Aufruf + Gleitkomma
    const char* quelle =
        "Helfer || (x | G64) -> G64 { ergo x + 1. }\n"
        "Druck || (p | G64; f | D64) -> G64\n"
        "{\n"
        "    a1 |= p + 1. a2 |= p + 2. a3 |= p + 3. a4 |= p + 4.\n"
        "    a5 |= p + 5. a6 |= p + 6. a7 |= p + 7. a8 |= p + 8.\n"
        "    a9 |= p + 9. a10 |= p + 10. a11 |= p + 11. a12 |= p + 12.\n"
        "    g1 |= f + 1,5. g2 |= f + 2,5.\n"
        "    h |= Helfer(a1).\n"
        "    s |= a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + h.\n"
        "    ergo s + G64(g1 + g2).\n"
        "}\n"
        "Ausführen || () -> G32 { ergo G32(Druck(10; 2,0)). }\n";

    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("regalloc_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O1);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul für Linear-Scan-Test konnte nicht erstellt werden");

    SPF_ir_routine_t* r_druck = spf_ir_routine_suchen(modul, bis_text("Druck"));
    TEST_ANNAHME_IST_NICHT_NULL(r_druck, "Routine Druck nicht gefunden");

    // Win64: 6 Callee-Saved GPRs (RBX,RSI,RDI,R12..R14; R15 trägt die umgebung) & XMM6..XMM15 -> 12 Call-überlebende GPRs erzwingen Spills!
    SPF_x64_regalloc_t* ra_win = spf_x64_regalloc_erstellen(&sp);
    const SPF_x64_auswahl_t* aw = spf_x64_auswahl_berechnen(&sp, modul, r_druck, true);
    spf_x64_regalloc_berechnen(&sp, ra_win, r_druck, aw, SPF_X64_ZIEL_WIN64);
    TEST_ANNAHME(ra_win->gpr_zugewiesen > 0, "Win64 Linear-Scan muss GPRs zuweisen");
    TEST_ANNAHME(ra_win->xmm_zugewiesen > 0, "Win64 Linear-Scan muss XMM-Register zuweisen");
    TEST_ANNAHME(ra_win->spill_anzahl > 0, "Win64 Linear-Scan muss bei >7 Call-überlebenden GPRs spillen");
    TEST_ANNAHME(ra_win->genutzte_callee_gpr_maske != 0, "Win64 muss Callee-Saved GPR-Maske pflegen");
    TEST_ANNAHME(ra_win->genutzte_callee_xmm_maske != 0, "Win64 muss Callee-Saved XMM6..15 nutzen");

    // SysV: 4 Callee-Saved GPRs (RBX,R12..R14) & keine Callee-Saved XMMs (Call-überlebende Floats spillen!)
    SPF_x64_regalloc_t* ra_sysv = spf_x64_regalloc_erstellen(&sp);
    spf_x64_regalloc_berechnen(&sp, ra_sysv, r_druck, aw, SPF_X64_ZIEL_SYSV);
    TEST_ANNAHME(ra_sysv->gpr_zugewiesen > 0, "SysV Linear-Scan muss GPRs zuweisen");
    TEST_ANNAHME(ra_sysv->spill_anzahl >= ra_win->spill_anzahl, "SysV muss mindestens so viele Spills haben wie Win64");
    TEST_ANNAHME_GL_G32(0, (g32)ra_sysv->genutzte_callee_xmm_maske, "SysV hat keine Callee-Saved XMMs");

    // Kein Call-überlebender Wert darf in Caller-Saved-Register liegen
    for (g32 v = 0; v < ra_sysv->wert_anzahl; ++v)
    {
        SPF_x64_wert_ort_t o = ra_sysv->orte[v];
        if (o.überlebt_aufruf && o.art == SPF_X64_ORT_GPR)
        {
            w32 ist_cs = (o.reg == SPF_X64_RBX || o.reg == SPF_X64_R12 || o.reg == SPF_X64_R13 ||
                          o.reg == SPF_X64_R14);
            TEST_ANNAHME(ist_cs, "SysV Call-überlebender GPR muss callee-saved sein");
        }
        if (o.überlebt_aufruf && o.art == SPF_X64_ORT_XMM)
        {
            TEST_ANNAHME(false, "SysV Call-überlebender XMM muss gespillt werden");
        }
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_coff_und_elf64_objekt_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    const char* quelle =
        "g_wert | G64 = 7.\n"
        "Zeiger || vertrag { Hole || (*ego) -> G64. }\n"
        "Ding || schablone { x | G64. }\n"
        "impl Zeiger für Ding { Hole || (*ego) -> G64 { ergo ego/x + g_wert. } }\n"
        "Rufe || (z | *dyn Zeiger) -> G64 { ergo z/Hole(). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    d | Ding = { /x = 35 }.\n"
        "    #ausgabe »Objekt-Prüfung«\n"
        "    ergo G32(Rufe(&d)).\n"
        "}\n";

    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("obj_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul fehlgeschlagen");

    SPF_diagnostik_t* diag = spf_diagnostik(&sp);

    // 1. COFF .obj (Win64) prüfen
    SPF_backend_t b_win = spf_x64_backend_für_ziel(SPF_X64_ZIEL_WIN64);
    SPF_x64_artefakt_t* art_win = (SPF_x64_artefakt_t*)b_win.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME_IST_NICHT_NULL(art_win, "Win64-COFF-Übersetzung fehlgeschlagen");
    TEST_ANNAHME(art_win->objekt.größe > 200, "COFF-Objekt zu klein");
    // COFF Machine = 0x8664 (little-endian: 0x64, 0x86), NumberOfSections = 6
    TEST_ANNAHME_GL_G32(0x64, art_win->objekt.daten[0], "COFF Machine Lo-Byte muss 0x64 sein");
    TEST_ANNAHME_GL_G32(0x86, art_win->objekt.daten[1], "COFF Machine Hi-Byte muss 0x86 sein");
    TEST_ANNAHME_GL_G32(6, art_win->objekt.daten[2], "COFF muss 4 Sektionen, .pdata und .xdata besitzen");
    TEST_ANNAHME_GL_G32(0x70, art_win->objekt.daten[20 + 38] & 0xF0, ".text muss an Cachezeilen beginnen (ALIGN_64BYTES)");
    TEST_ANNAHME(art_win->statistik.code_bytes > 0, "COFF muss Maschinencode enthalten");
    TEST_ANNAHME(art_win->statistik.relro_bytes > 0, "COFF muss VTable/Texttabelle enthalten");
    TEST_ANNAHME(art_win->statistik.bss_bytes >= 8, "COFF muss globale .bss-Variable enthalten");

    // 2. ELF64 .o (SysV) prüfen
    SPF_backend_t b_elf = spf_x64_backend_für_ziel(SPF_X64_ZIEL_SYSV);
    SPF_x64_artefakt_t* art_elf = (SPF_x64_artefakt_t*)b_elf.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME_IST_NICHT_NULL(art_elf, "SysV-ELF64-Übersetzung fehlgeschlagen");
    TEST_ANNAHME(art_elf->objekt.größe > 200, "ELF64-Objekt zu klein");
    TEST_ANNAHME_GL_G32(0x7F, art_elf->objekt.daten[0], "ELF Magic[0] = 0x7F");
    TEST_ANNAHME_GL_G32('E',  art_elf->objekt.daten[1], "ELF Magic[1] = 'E'");
    TEST_ANNAHME_GL_G32('L',  art_elf->objekt.daten[2], "ELF Magic[2] = 'L'");
    TEST_ANNAHME_GL_G32('F',  art_elf->objekt.daten[3], "ELF Magic[3] = 'F'");
    TEST_ANNAHME_GL_G32(2,    art_elf->objekt.daten[4], "ELFCLASS64 = 2");
    TEST_ANNAHME_GL_G32(1,    art_elf->objekt.daten[5], "ELFDATA2LSB = 1");
    TEST_ANNAHME_GL_G32(1,    art_elf->objekt.daten[16], "e_type = ET_REL (1)");
    TEST_ANNAHME_GL_G32(62,   art_elf->objekt.daten[18], "e_machine = EM_X86_64 (62)");
    TEST_ANNAHME_GL_G32(13,   art_elf->objekt.daten[60], "e_shnum = 11 Sektionen, .eh_frame und seine Relokationen");

    // 3. Objektdatei auf Platte schreiben (-c) und wieder entfernen
    BIS_text_t obj_pfad = bis_text("e/qs_x64_prüf.obj");
    TEST_ANNAHME(spf_x64_objekt_schreiben(&schöpfer->bs, art_win, obj_pfad), "Objektdatei schreiben fehlgeschlagen");
    TEST_ANNAHME(bis_bs_datei_existiert(&schöpfer->bs, obj_pfad), "Geschriebene Objektdatei muss existieren");
    bis_bs_datei_löschen(&schöpfer->bs, obj_pfad);

    // 4. AOT-Ausführen über SPF_backend_t meldet sauber (kein Absturz)
    SPF_backend_ergebnis_t aot_erg = b_win.Ausführen(&sp, art_win, bis_text("Ausführen"), (SPF_backend_optionen_t){0});
    TEST_ANNAHME(!aot_erg.erfolgreich, "AOT-Backend::Ausführen muss false liefern");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

typedef struct QS_objekt_abschnitt_t
{
    const n8* daten;
    n32 größe;
    n32 reloks;
} QS_objekt_abschnitt_t;

static n64
qs_zahl(const n8* daten, g32 bytes)
{
    n64 erg = 0;
    memcpy(&erg, daten, (size_t)bytes); // x86-64: niedrigstes Byte zuerst
    return erg;
}

static QS_objekt_abschnitt_t
qs_coff_abschnitt(const SPF_x64_artefakt_t* artefakt, const char* name)
{
    const n8* d = artefakt->objekt.daten;
    for (n64 s = 0; s < qs_zahl(d + 2, 2); ++s)
    {
        const n8* kopf = d + 20 + s * 40;
        if (strncmp((const char*)kopf, name, 8) == 0)
        {
            return (QS_objekt_abschnitt_t){ d + qs_zahl(kopf + 20, 4), (n32)qs_zahl(kopf + 16, 4), (n32)qs_zahl(kopf + 32, 2) };
        }
    }
    return (QS_objekt_abschnitt_t){0};
}

static QS_objekt_abschnitt_t
qs_elf_abschnitt(const SPF_x64_artefakt_t* artefakt, const char* name)
{
    const n8* d = artefakt->objekt.daten;
    const n8* köpfe = d + qs_zahl(d + 40, 8);
    const n8* namen = d + qs_zahl(köpfe + qs_zahl(d + 62, 2) * 64 + 24, 8);
    for (n64 s = 0; s < qs_zahl(d + 60, 2); ++s)
    {
        const n8* kopf = köpfe + s * 64;
        if (strcmp((const char*)namen + qs_zahl(kopf, 4), name) == 0)
        {
            return (QS_objekt_abschnitt_t){ d + qs_zahl(kopf + 24, 8), (n32)qs_zahl(kopf + 32, 8), 0 };
        }
    }
    return (QS_objekt_abschnitt_t){0};
}

static w32
qs_enthält(QS_objekt_abschnitt_t a, const char* text)
{
    size_t länge = strlen(text) + 1; // samt Ende
    for (size_t i = 0; i + länge <= a.größe; ++i)
    {
        if (memcmp(a.daten + i, text, länge) == 0)
        {
            return true;
        }
    }
    return false;
}

// Was Visual Studio, gdb und lldb lesen, muss in sich stimmen; angezeigt haben sie es von Hand geprüft (sss-3qs.3)
Prüfung_Ergebnis
x64_prüfer_inspektion_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* quelle =
        "Option[T] || variante { Nichts. Etwas | T. }\n"
        "Knoten || schablone { wert_hier | G32. nächster | Option[*Knoten] = /Nichts. }\n"
        "Form || variante { Leer. Kreis | D64. Rechteck | (G32; G32). Punkt | { x | G32. }. }\n"
        "zähler | G32 = 3.\n"
        "Summe || (k | *Knoten; faktor | G32) -> G32\n"
        "{\n"
        "    erg | G32 = 0.\n"
        "    für i | 0..zähler\n"
        "    {\n"
        "        schritt |= k/wert_hier * faktor.\n"
        "        erg += schritt.\n"
        "    }\n"
        "    ergo erg.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    k | Knoten = { /wert_hier = 7 }.\n"
        "    form | Form = /Rechteck(2; 3).\n"
        "    wenn form == /Leer { ergo 1. }\n"
        "    ergo Summe(&k; 2).\n"
        "}\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, schöpfer->bs, bis_text("insp_test.sss"), bis_text((char*)quelle),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul fehlgeschlagen");
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_backend_t windows = spf_x64_backend_für_ziel(SPF_X64_ZIEL_WIN64);
    SPF_backend_t linux_ziel = spf_x64_backend_für_ziel(SPF_X64_ZIEL_SYSV);

    // Abwicklungsdaten gibt es immer, alles andere nur auf Wunsch
    SPF_x64_artefakt_t* ohne = (SPF_x64_artefakt_t*)windows.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME(ohne != NULL && qs_coff_abschnitt(ohne, ".pdata").größe > 0, "Ohne --inspektion fehlt .pdata");
    TEST_ANNAHME(qs_coff_abschnitt(ohne, ".debug$S").größe == 0, "Ohne --inspektion gibt es kein CodeView");
    modul->inspektion = true;
    modul->inspektion_skript = bis_text("skript = 1\n");
    SPF_x64_artefakt_t* coff = (SPF_x64_artefakt_t*)windows.Übersetzen(&sp, modul, diag);
    SPF_x64_artefakt_t* elf = (SPF_x64_artefakt_t*)linux_ziel.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME(coff != NULL && elf != NULL, "Übersetzen mit --inspektion fehlgeschlagen");

    // .pdata: aufsteigende Bereiche, je drei Verweise; .xdata: Version 1, Rahmen über RBP
    QS_objekt_abschnitt_t pdata = qs_coff_abschnitt(coff, ".pdata");
    QS_objekt_abschnitt_t xdata = qs_coff_abschnitt(coff, ".xdata");
    TEST_ANNAHME(pdata.größe >= 24 && pdata.größe % 12 == 0 && pdata.reloks == pdata.größe / 4, ".pdata ist unvollständig");
    n64 ende = 0;
    for (n32 i = 0; i < pdata.größe; i += 12)
    {
        n64 von = qs_zahl(pdata.daten + i, 4);
        n64 bis = qs_zahl(pdata.daten + i + 4, 4);
        n64 info = qs_zahl(pdata.daten + i + 8, 4);
        TEST_ANNAHME(von >= ende && von < bis, ".pdata muss aufsteigend sortiert sein");
        TEST_ANNAHME(info + 4 <= xdata.größe && xdata.daten[info] == 1, "Abwicklungsdaten müssen Version 1 haben");
        TEST_ANNAHME_GL_G32(5, xdata.daten[info + 3] & 15, "Der Rahmen hängt an RBP");
        ende = bis;
    }

    // .debug$T: Sätze auf 4 Bytes, Verweise nur auf frühere Typen
    QS_objekt_abschnitt_t typen = qs_coff_abschnitt(coff, ".debug$T");
    TEST_ANNAHME(typen.größe > 4 && qs_zahl(typen.daten, 4) == 4, ".debug$T beginnt mit der Kennung 4");
    n64 nummer = 0x1000;
    n32 stelle = 4;
    for (; stelle < typen.größe; ++nummer)
    {
        n32 länge = (n32)qs_zahl(typen.daten + stelle, 2) + 2;
        TEST_ANNAHME(länge % 4 == 0, "Typsätze müssen auf 4 Bytes enden");
        if (qs_zahl(typen.daten + stelle + 2, 2) == 0x1002)
        {
            TEST_ANNAHME(qs_zahl(typen.daten + stelle + 4, 4) < nummer, "Ein Zeiger verweist nur auf frühere Typen");
        }
        stelle += länge;
    }
    TEST_ANNAHME(stelle == typen.größe, ".debug$T muss genau aufgehen");
    TEST_ANNAHME(qs_enthält(typen, "Knoten") && qs_enthält(typen, "Form::Art") && qs_enthält(typen, "wert_hier"),
        "Typen und ihre Felder fehlen in .debug$T");
    TEST_ANNAHME(qs_enthält(typen, "Form::Punkt") && qs_enthält(typen, "Option<Knoten*>"),
        "Fälle mit Feldern heißen Typ::Fall, Typargumente stehen wie in C++");

    // natvis: je Variante ein Eintrag, Zeiger-Optionen haben ihre Kennzahl im Zeiger
    const char* natvis = coff->natvis.daten;
    TEST_ANNAHME(coff->natvis.größe > 0 && elf->natvis.größe == 0, "natvis gibt es nur für Windows");
    TEST_ANNAHME(strstr(natvis, "<Type Name=\"Form\"><DisplayString Condition=\"(long long)art == 0\">/Leer</DisplayString>"
        "<DisplayString Condition=\"(long long)art == 1\">/Kreis({inhalt.Kreis})</DisplayString>"
        "<DisplayString Condition=\"(long long)art == 2\">/Rechteck {inhalt.Rechteck}</DisplayString>") != NULL,
        "natvis für eine Variante ist falsch");
    TEST_ANNAHME(strstr(natvis, "<ExpandedItem Condition=\"(long long)art == 3\">inhalt.Punkt</ExpandedItem>") != NULL,
        "natvis muss die Felder eines Falls offen zeigen");
    TEST_ANNAHME(strstr(natvis, "<Type Name=\"Option&lt;Knoten*&gt;\"><DisplayString Condition=\"(long long)art == 0\">/Nichts") != NULL,
        "natvis für eine Zeiger-Option ist falsch");

    // .debug$S: Teile gehen auf, jeder Block wird geschlossen
    QS_objekt_abschnitt_t symbole = qs_coff_abschnitt(coff, ".debug$S");
    g32 tiefe = 0;
    g32 zeilenteile = 0;
    for (stelle = 4; stelle < symbole.größe;)
    {
        n64 art = qs_zahl(symbole.daten + stelle, 4);
        n32 größe = (n32)qs_zahl(symbole.daten + stelle + 4, 4);
        zeilenteile += art == 0xF2 ? 1 : 0;
        for (n32 s = 0; art == 0xF1 && s < größe; s += (n32)qs_zahl(symbole.daten + stelle + 8 + s, 2) + 2)
        {
            n64 satz = qs_zahl(symbole.daten + stelle + 8 + s + 2, 2);
            tiefe += satz == 0x110F || satz == 0x1103 ? 1 : satz == 0x0006 ? -1 : 0;
            TEST_ANNAHME(tiefe >= 0, "Ein Block endet, der nie begann");
        }
        stelle += 8 + ((größe + 3) & ~3U);
    }
    TEST_ANNAHME(stelle == symbole.größe && tiefe == 0, "Blöcke in .debug$S müssen aufgehen");
    TEST_ANNAHME(zeilenteile >= 2, "Jede Routine braucht Zeilen");
    TEST_ANNAHME(qs_enthält(symbole, "Summe") && qs_enthält(symbole, "schritt") && qs_enthält(symbole, "zähler"),
        "Routinen und Variablen fehlen in .debug$S");

    // DWARF: Längen am Anfang stimmen, Namen sind da
    QS_objekt_abschnitt_t info = qs_elf_abschnitt(elf, ".debug_info");
    QS_objekt_abschnitt_t zeilen = qs_elf_abschnitt(elf, ".debug_line");
    TEST_ANNAHME(info.größe > 11 && qs_zahl(info.daten, 4) == info.größe - 4, "Länge von .debug_info stimmt nicht");
    TEST_ANNAHME(zeilen.größe > 10 && qs_zahl(zeilen.daten, 4) == zeilen.größe - 4, "Länge von .debug_line stimmt nicht");
    TEST_ANNAHME(qs_enthält(info, "Summe") && qs_enthält(info, "schritt") && qs_enthält(info, "Rechteck"),
        "Routinen, Variablen und Typen fehlen in .debug_info");
    QS_objekt_abschnitt_t skript = qs_elf_abschnitt(elf, ".debug_gdb_scripts");
    const char erwartet[] = "\x04sss-darstellung\nskript = 1\n"; // Kennung 4: Python-Text, davor sein Name
    TEST_ANNAHME(skript.größe == sizeof(erwartet) && memcmp(skript.daten, erwartet, sizeof(erwartet)) == 0,
        ".debug_gdb_scripts ist falsch aufgebaut");
    QS_objekt_abschnitt_t rahmen = qs_elf_abschnitt(elf, ".eh_frame");
    g32 einträge = 0;
    for (stelle = 0; stelle < rahmen.größe; ++einträge)
    {
        n32 länge = (n32)qs_zahl(rahmen.daten + stelle, 4) + 4;
        TEST_ANNAHME(länge % 8 == 0, "Einträge in .eh_frame müssen auf 8 Bytes enden");
        stelle += länge;
    }
    TEST_ANNAHME(stelle == rahmen.größe && einträge == (g32)(pdata.größe / 12) + 1, ".eh_frame braucht je Routine einen Eintrag");

    // Das Programm selbst rechnet wie zuvor
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_inspektion.exe";
#else
    const char* exe = "e/qs_x64_inspektion";
#endif
    g32 exit_code = 0;
    char ausgabe_puffer[1024] = {0};
    w32 ok = qs_x64_nativ_bauen_und_ausführen(
        &sp, &schöpfer->bs, modul, exe, &exit_code, ausgabe_puffer, (g64)sizeof(ausgabe_puffer));
    TEST_ANNAHME(ok, "Verknüpfen mit --inspektion fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, exit_code, "Das Ergebnis darf sich nicht ändern");
#if defined(_WIN32) || defined(WIN32)
    TEST_ANNAHME(bis_bs_datei_existiert(&schöpfer->bs, bis_text("e/qs_x64_inspektion.pdb")), "Die PDB fehlt");
    bis_bs_datei_löschen(&schöpfer->bs, bis_text("e/qs_x64_inspektion.pdb"));
#endif

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// darstellung.py erkennt die Sammlungen an ihren Feldern; ändert sich dort eins, muss das Skript mitziehen
Prüfung_Ergebnis
x64_prüfer_darstellung_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* quelle =
        "#import \"std/sammlung/liste.sss\". #import \"std/sammlung/ring.sss\".\n"
        "#import \"std/sammlung/tabelle.sss\". #import \"std/sammlung/menge.sss\".\n"
        "Ausführen || () -> G32 { l | Liste[G32]. r | Ring[G32]. t | Tabelle[G32; G32]. m | Menge[G32]. ergo 0. }\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, schöpfer->bs, bis_text("d/darstellung_test.sss"),
        bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul fehlgeschlagen");
    BIS_datei_t datei = {0};
    TEST_ANNAHME(schöpfer->bs.DateiEinlesen(bis_text("d/std/inspektion/darstellung.py"), &datei), "darstellung.py fehlt");
    char* skript = (char*)sp.Anfordern(&sp, datei.inhalt.größe + 1);
    memcpy(skript, datei.inhalt.daten, (size_t)datei.inhalt.größe);
    skript[datei.inhalt.größe] = '\0';
    bis_bs_datei_freigeben(&schöpfer->bs, &datei);

    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
    TEST_ANNAHME_IST_NICHT_NULL(r, "Ausführen fehlt");
    TEST_ANNAHME_GL_G32(4, (g32)bis_sf_anzahl(&r->variablen), "Vier Sammlungen erwartet");
    for (n64 v = 0; v < bis_sf_anzahl(&r->variablen); ++v)
    {
        SEM_datentyp_t* dt = sem_datentyp_voll(bis_sf_element(&r->variablen, v)->datentyp);
        BIS_text_t name = dt->generik_vorlage->symbol->name;
        char zeile[256];
        int n = snprintf(zeile, sizeof(zeile), "'%.*s': [", (int)name.größe, name.daten);
        for (g32 f = 0; f < bis_feld_anzahl(dt->schablone.eigenschaften); ++f)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, f);
            n += snprintf(zeile + n, sizeof(zeile) - (size_t)n, "%s'%.*s'", f > 0 ? ", " : "", (int)e->name.größe, e->name.daten);
        }
        snprintf(zeile + n, sizeof(zeile) - (size_t)n, "],");
        TEST_ANNAHME(strstr(skript, zeile) != NULL, "FELDER in darstellung.py passt nicht zur Standardbibliothek");
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_nativ_e2e_und_abi_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    const char* quelle =
        "g_offset | G64 = 100.\n"
        "SummeAcht || (a | G64; b | G64; c | G64; d | G64; e | G64; f | G64; g | G64; h | G64) -> G64\n"
        "{\n"
        "    ergo a + b + c + d + e + f + g + h.\n"
        "}\n"
        "Gemischt || (a | G64; x | D64; b | G64; y | D64; c | G64; z | D64) -> D64\n"
        "{\n"
        "    ergo D64(a + b + c) + x + y + z.\n"
        "}\n"
        "Fib || (n | G64) -> G64\n"
        "{\n"
        "    wenn n <= 1 { ergo n. }\n"
        "    ergo Fib(n - 1) + Fib(n - 2).\n"
        "}\n"
        "Teile_64 || (a | G64; b | G64) -> G64 { ergo a : b. }\n"
        "Rest_64 || (a | G64; b | G64) -> G64 { ergo a % b. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    #ausgabe SummeAcht(1; 2; 3; 4; 5; 6; 7; 8)\n"
        "    #ausgabe Gemischt(10; 1,5; 20; 2,5; 30; 3,5)\n"
        "    #ausgabe Fib(10) + g_offset\n"
        "    u | N64 = 18446744073709551615.\n"
        "    annahme(u > 0 ∧ u == 18446744073709551615).\n"
        "    klein | G64 = G64/MIN. minus | G64 = Fib(2) - 2.\n"
        "    annahme(klein : minus == klein ∧ klein % minus == 0 ∧ klein : -1 == klein ∧ klein % -1 == 0).\n"
        "    annahme(Teile_64(klein; -1) == klein ∧ Rest_64(klein; -1) == 0 ∧ Teile_64(-43; 5) == -8 ∧ Rest_64(-43; 5) == -3).\n"
        "    s1 | Text = »Äpfel«.\n"
        "    s2 | Text = »Äpfel«.\n"
        "    annahme(s1 == s2 ∧ s1 != »Birnen«).\n"
        "    #ausgabe s1\n"
        "    ergo 42.\n"
        "}\n";

    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_x64.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "E2E-IR fehlgeschlagen");

        // VM-Referenz
        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        TEST_ANNAHME(vm_erg.erfolgreich, "VM-Ausführung fehlgeschlagen");
        TEST_ANNAHME_GL_G32(42, (g32)vm_erg.rückgabe_ganz, "VM muss 42 liefern");
        bis_sf_hinzufügen(&sp, &vm_buf, '\0');
        char vm_str[1024];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        // Native x64-Ausführung
        g32 nat_code = -1;
        char nat_str[1024];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_e2e.exe";
#else
        const char* exe = "e/qs_x64_e2e";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(42, nat_code, "Natives Executable muss Exit-Code 42 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Native Ausgabe muss exakt der VM entsprechen");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_nativ_sicherheit_und_fallen_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_trap.exe";
#else
    const char* exe = "e/qs_x64_trap";
#endif

    // 1. Geprüfter Überlauf in Debug muss mit Exit-Code != 0 abbrechen
    const char* q_ov =
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | G8 = 120.\n"
        "    b | G8 = 20.\n"
        "    c | G8 = a + b.\n"
        "    ergo G32(c).\n"
        "}\n";
    SPF_ir_modul_t* m_ov = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("ov.sss"), bis_text((char*)q_ov),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(m_ov, "Überlauf-IR fehlgeschlagen");
    g32 rc = 0;
    char out[512];
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, m_ov, exe, &rc, out, (g64)sizeof(out)),
        "Überlauf-Programm konnte nicht ausgeführt werden");
    TEST_ANNAHME(rc != 0, "Geprüfter G8-Überlauf muss nativ mit Fehlercode != 0 abbrechen");

    // 2. Division durch Null muss nativ mit Fehlercode != 0 abbrechen
    const char* q_div0 =
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | G32 = 10.\n"
        "    b | G32 = 0.\n"
        "    ergo a : b.\n"
        "}\n";
    SPF_ir_modul_t* m_div0 = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("div0.sss"), bis_text((char*)q_div0),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(m_div0, "Div0-IR fehlgeschlagen");
    rc = 0;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, m_div0, exe, &rc, out, (g64)sizeof(out)),
        "Div0-Programm konnte nicht ausgeführt werden");
    TEST_ANNAHME(rc != 0, "Division durch Null muss nativ mit Fehlercode != 0 abbrechen");

    // 3. Umbruch-Arithmetik (+%, -%, *%) darf nicht abbrechen und bricht exakt um
    const char* q_wrap =
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | N8 = 250.\n"
        "    b | N8 = a +% 10.\n"
        "    c | N8 = 2 -% 5.\n"
        "    annahme(b == 4 ∧ c == 253).\n"
        "    ergo 0.\n"
        "}\n";
    SPF_ir_modul_t* m_wrap = qs_x64_text_zu_ir(
        &sp, schöpfer->bs, bis_text("wrap.sss"), bis_text((char*)q_wrap),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME_IST_NICHT_NULL(m_wrap, "Umbruch-IR fehlgeschlagen");
    rc = -1;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, m_wrap, exe, &rc, out, (g64)sizeof(out)),
        "Umbruch-Programm konnte nicht ausgeführt werden");
    TEST_ANNAHME_GL_G32(0, rc, "Umbruch-Arithmetik muss Exit-Code 0 liefern");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_alle_beispiele_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    static const char* beispiele[] = {
        "d/beispiel_variante_weiche.sss",
        "d/beispiel_feld_kurzformen.sss",
        "d/beispiel_mehrfach_rueckgabe.sss",
        "d/beispiel_vertrag_impl_generiks.sss",
        "d/beispiel_sicherheit_umgebung_ea.sss",
        "d/beispiel_plattform_pfade.sss",
        "d/beispiel_robustheit_verschachtelung.sss",
        "d/beispiel_ereignisse_pipeline.sss",
        "d/beispiel_ssa_optimierung.sss",
        "d/beispiel_lsp_parallel.sss",
        "d/beispiel_natives_backend.sss",
        "d/beispiel_fuer_schleifen.sss",
        "d/beispiel_backend_optimierung.sss",
        "d/beispiel_schmale_ganzzahlen.sss",
        "d/beispiel_teilen_umbruch.sss",
    };

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_beispiel.exe";
#else
    const char* exe = "e/qs_x64_beispiel";
#endif

    for (size_t i = 0; i < sizeof(beispiele) / sizeof(beispiele[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        BIS_text_t pfad = bis_text((char*)beispiele[i]);
        BIS_datei_t datei = {0};
        if (!bis_speicher_datei_einlesen(&sp, &schöpfer->bs, pfad, &datei))
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "Beispielprogramm konnte nicht gelesen werden");
        }

        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, pfad, datei.inhalt,
            SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2);
        if (modul == NULL)
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "IR-Erzeugung fehlgeschlagen");
        }

        // VM-Ausführung als Referenz
        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        if (vm_prog == NULL)
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "VM-Übersetzung fehlgeschlagen");
        }
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        if (!vm_erg.erfolgreich || vm_erg.rückgabe_ganz != 0)
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "VM-Referenz fehlgeschlagen");
        }

        n64 vn = bis_sf_anzahl(&vm_buf);
        char* vm_str = (char*)sp.Anfordern(&sp, (g64)vn + 1);
        for (n64 k = 0; k < vn; ++k) vm_str[k] = bis_sf_wert(&vm_buf, k);
        vm_str[vn] = '\0';
        qs_x64_zeilenenden_normalisieren(vm_str);

        // Native x64-Ausführung
        g32 nat_code = -1;
        char nat_str[8192];
        if (!qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)))
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "Natives x64-Bauen/Ausführen fehlgeschlagen");
        }
        if (nat_code != 0)
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "Natives x64-Programm lieferte Exit-Code != 0");
        }
        if (strcmp(vm_str, nat_str) != 0)
        {
            bis_speicher_arena_zerstören(&sp);
            TEST_ANNAHME(false, "Native x64-Ausgabe weicht von der VM ab");
        }

        bis_speicher_arena_zerstören(&sp);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_ausgabe_ohne_verzeichnis_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("ohne_verzeichnis.sss"), bis_text("Ausführen || () { #ausgabe 7 }"),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");

#if defined(_WIN32) || defined(WIN32)
    const char* ziel = "qs_x64_über.exe";
    const char* start = ".\\qs_x64_über.exe";
    // Ohne Entwicklerumgebung muss Clang Visual Studio selbst finden, und nichts darf darauf angewiesen
    // sein, dass Windows Programme im aktuellen Verzeichnis sucht
    char* lib_vorher = getenv("LIB") != NULL ? _strdup(getenv("LIB")) : NULL;
    w32 variable_war_gesetzt = getenv("NoDefaultCurrentDirectoryInExePath") != NULL;
    _putenv_s("LIB", "");
    _putenv_s("NoDefaultCurrentDirectoryInExePath", "1");
#else
    const char* ziel = "qs_x64_über";
    const char* start = "./qs_x64_über";
#endif

    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_backend_t backend = spf_x64_backend();
    SPF_x64_artefakt_t* art = (SPF_x64_artefakt_t*)backend.Übersetzen(&sp, modul, diag);
    w32 verknüpft = art != NULL && spf_x64_verknüpfen(&sp, &bs, art, bis_text((char*)ziel), diag);

#if defined(_WIN32) || defined(WIN32)
    _putenv_s("LIB", lib_vorher != NULL ? lib_vorher : "");
    if (!variable_war_gesetzt)
    {
        _putenv_s("NoDefaultCurrentDirectoryInExePath", "");
    }
    free(lib_vorher);
#endif

    TEST_ANNAHME(verknüpft, "Verknüpfen ohne Verzeichnisanteil fehlgeschlagen");
    TEST_ANNAHME(bis_bs_datei_existiert(&bs, bis_text((char*)ziel)), "Ausgabedatei mit Umlaut fehlt");

    const char* args[] = { start };
    char ausgabe[256] = {0};
    g32 code = -1;
    w32 ok = bis_bs_prozess_ausführen(&bs, args, 1, &code, ausgabe, (g64)sizeof(ausgabe), NULL);
    bis_bs_datei_löschen(&bs, bis_text((char*)ziel));
    TEST_ANNAHME(ok, "Erzeugtes Programm konnte nicht gestartet werden");
    TEST_ANNAHME(strstr(ausgabe, "7") != NULL, "Erzeugtes Programm muss 7 ausgeben");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_nativ_128_bit_registerpaare_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    const char* quelle =
        "Misch || (a | N128; b | N64; c | N128; d | N64; e | G128) -> G128\n"
        "{\n"
        "    ergo G128(a) +% G128(b) *% 3 +% G128(c) +% G128(d) +% e.\n"
        "}\n"
        "Paar || (a | N128; b | N128) -> (u | N128; v | N128)\n"
        "{\n"
        "    ergo b; a +% 1.\n"
        "}\n"
        "Arbeite || (n | N64) -> N128\n"
        "{\n"
        "    x | N128 = 100000000000000000000000.\n"
        "    y | N128 = 18446744073709551615.\n"
        "    z | N128 = 7.\n"
        "    w | G128 = -5.\n"
        "    k | N64 = 3.\n"
        "    m | N64 = 11.\n"
        "    i | N64 = 0.\n"
        "    solange i < n\n"
        "    {\n"
        "        x = x +% y *% z.\n"
        "        y = x : 7 +% N128(k).\n"
        "        w = Misch(x; k; y; m; w).\n"
        "        u; v |= Paar(z; y).\n"
        "        z = u % 1000000007.\n"
        "        y = v.\n"
        "        wenn x > y { z = z +% (x -% y) % 13. } sonst { z = z +% 1. }\n"
        "        k = (k *% 31 +% N64(x % 1000)) % 1000003.\n"
        "        m = m +% k.\n"
        "        i += 1.\n"
        "    }\n"
        "    #ausgabe x\n"
        "    #ausgabe y\n"
        "    #ausgabe w\n"
        "    #ausgabe w < 0\n"
        "    #ausgabe D64(w) < 0,0\n"
        "    ergo x +% y +% z +% N128(k) +% N128(m).\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    #ausgabe Arbeite(25)\n"
        "    faltbar | N128 = 340282366920938463463374607431768211455.\n"
        "    #ausgabe faltbar : 3 * 3\n"
        "    #ausgabe #! G128(0) - G128(170141183460469231731687303715884105727)\n"
        "    ergo 42.\n"
        "}\n";

    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_128.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "128-Bit-IR fehlgeschlagen");

        // In mindestens einer Routine müssen Werte als Registerpaar vergeben sein
        g32 paare = 0;
        for (n64 ri = 0; ri < bis_sf_anzahl(&modul->routinen); ++ri)
        {
            SPF_x64_regalloc_t* ra = spf_x64_regalloc_erstellen(&sp);
            SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
            spf_x64_regalloc_berechnen(
                &sp, ra, r, spf_x64_auswahl_berechnen(&sp, modul, r, true), SPF_X64_ZIEL_WIN64);
            for (g32 v = 0; v < ra->wert_anzahl; ++v)
            {
                if (ra->orte[v].art == SPF_X64_ORT_PAAR) paare += 1;
            }
        }
        TEST_ANNAHME(paare > 0, "128-Bit-Werte müssen in Registerpaaren liegen können");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        TEST_ANNAHME(vm_erg.erfolgreich, "VM-Ausführung fehlgeschlagen");
        char vm_str[2048];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[2048];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_128.exe";
#else
        const char* exe = "e/qs_x64_128";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(42, nat_code, "Natives Executable muss Exit-Code 42 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Native Ausgabe muss exakt der VM entsprechen");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_d32_genauigkeit_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    // Jede Stelle, an der ein D32-Wert entsteht; `Prüfe` verbirgt die Operanden vor dem Falten
    const char* quelle =
        "ZEHNTEL || 0,1.\n"
        "DOPPEL || 2,0 * ZEHNTEL.\n"
        "RUND || D32(0,1).\n"
        "Prüfe || (gross | D32; eins | D32; n | D32; q | D32; zahl | G32; natur | N64) -> G32\n"
        "{\n"
        "    annahme(gross + eins - gross == 0,0).\n"
        "    annahme(gross - (eins - gross) - gross == gross).\n"
        "    annahme(n * n - 16785408,0 == 0,0).\n"
        "    annahme(eins : q * q - eins == 0,0).\n"
        "    annahme(D32(zahl) - gross == 0,0).\n"
        "    annahme(D32(natur) - gross == 0,0).\n"
        "    summe | D32 = gross.\n"
        "    summe += eins.\n"
        "    annahme(summe - gross == 0,0).\n"
        "    zehntel | D32 = 0,1.\n"
        "    annahme(D64(zehntel) != 0,1).\n"
        "    annahme(zehntel == D32(0,1)).\n"
        "    annahme(D64(D32(0,1)) == D64(zehntel)).\n"
        "    annahme(D64(D32(ZEHNTEL)) == D64(zehntel)).\n"
        "    annahme(D64(RUND) == D64(zehntel)).\n"
        "    genau | D64 = 0,1.\n"
        "    konstante | D64 = ZEHNTEL.\n"
        "    doppel | D64 = DOPPEL.\n"
        "    summe64 | D64 = 0,1 + 0,2.\n"
        "    annahme(konstante == genau).\n"
        "    annahme(D64(ZEHNTEL) == genau).\n"
        "    annahme(doppel == genau * 2,0).\n"
        "    annahme(genau * 0,0 + ZEHNTEL == genau).\n"
        "    annahme(summe64 - genau - 0,2 < 0,000000000001).\n"
        "    annahme(genau + (0,1 + 0,2) - genau - genau - 0,2 < 0,000000000001).\n"
        "    ergo 0.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    annahme(Prüfe(100000000,0; 1,0; 4097,0; 3,0; 100000001; 100000001) == 0).\n"
        "    gross | D32 = 100000000,0.\n"
        "    eins | D32 = 1,0.\n"
        "    zahl | G32 = 100000001.\n"
        "    annahme(gross + eins - gross == 0,0).\n"
        "    annahme(D32(zahl) - gross == 0,0).\n"
        "    ergo 42.\n"
        "}\n";

    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_d32.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "D32-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "VM-Übersetzung fehlgeschlagen");
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = NULL };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        TEST_ANNAHME(vm_erg.erfolgreich, "VM rechnet D32 nicht in einfacher Genauigkeit");

        g32 nat_code = -1;
        char nat_str[512];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_d32.exe";
#else
        const char* exe = "e/qs_x64_d32";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(42, nat_code, "Nativ rechnet D32 nicht in einfacher Genauigkeit");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Werte leben neben Befehlen, die RCX oder RDX überschreiben (x64_überschreibt in x64_regalloc.c); dazu Verbunde
// im Rahmen, die nur teilweise beschrieben werden, und `{}` für einen einfachen Typ
Prüfung_Ergebnis
x64_prüfer_feste_register_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* quelle =
        "Verbund || schablone { a | G64. b | N32. c | N16. d | N8. }\n"
        "Bit || #import \"std/bit.sss\".\n"
        "Schiebe || (a | G64; w | G64; c | G64) -> G64 { x |= Bit/SchiebeLinks(a; w). y |= Bit/SchiebeRechts(c; w). ergo x +% y +% a *% c +% w. }\n"
        "Teile || (a | G64; b | G64; c | G64) -> G64 { q |= a : b. r |= c % b. ergo q *% 1000 +% r +% a -% b -% c. }\n"
        "Schmal || (a | N8; b | N8; c | N64; d | N64) -> G64 { x |= a * b. y |= c * d. ergo G64(x) +% G64(y) +% G64(a) +% G64(d). }\n"
        "Breit || (a | G64; b | G64; c | G64) -> G64 { x |= G128(a) * G128(b) + G128(c). ergo G64(x % 1000003) +% a -% b +% c. }\n"
        "Kopie || (a | G64; b | G64; c | G64) -> G64\n"
        "{\n"
        "    v | Verbund = { /a = a; /d = 9 }.\n"
        "    w |= v.\n"
        "    w/a = b.\n"
        "    ergo v/a +% w/a *% 3 +% G64(w/b) +% G64(w/c) *% 7 +% G64(w/d) +% c.\n"
        "}\n"
        "Leer || (?T | typ) -> T { x | T = {}. ergo x. }\n"
        "Einfach || (a | D32; b | D32; n | G64) -> G64\n"
        "{\n"
        "    s | D32 = a.\n"
        "    für i | 0..4 { s = s * b + 0,1. wenn s > 100,0 { s = -s : 3,0. } }\n"
        "    ergo G64(s * 1000,0) +% n.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    #ausgabe Schiebe(5; 7; -900).\n"
        "    #ausgabe Teile(-1000; 7; 50).\n"
        "    #ausgabe Schmal(12; 20; 5000000000; 3).\n"
        "    #ausgabe Breit(-123456789012; 987654321; 5).\n"
        "    #ausgabe Kopie(1; 2; 3).\n"
        "    #ausgabe Leer(G32).\n"
        "    #ausgabe Leer(D32).\n"
        "    #ausgabe Einfach(3,3; 4,7; 1).\n"
        "    ergo 0.\n"
        "}\n";
    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_feste_register.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "IR fehlgeschlagen");
        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        TEST_ANNAHME(vm_erg.erfolgreich, "VM-Ausführung fehlgeschlagen");
        char vm_str[1024];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[1024];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_feste_register.exe";
#else
        const char* exe = "e/qs_x64_feste_register";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "Natives Programm muss 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Nativ und VM müssen dasselbe ausgeben");
        TEST_ANNAHME(strstr(nat_str, "\n0\n0,0\n") != NULL, "»{}« für einen einfachen Typ ist 0");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

static void
qs_x64_zahl_schreiben(FILE* f, const char* typ, n64 zahl, g32 bits, w32 vorzeichen)
{
    g64 wert = (g64)(zahl << (64 - bits)) >> (64 - bits);
    if (!vorzeichen)                            fprintf(f, "%llu", (unsigned long long)zahl);
    else if (wert == INT64_MIN >> (64 - bits))  fprintf(f, "%s/MIN", typ);
    else                                        fprintf(f, "%lld", (long long)wert);
}

// Durch eine Konstante wird multipliziert und geschoben, durch eine Variable mit DIV geteilt: Das Programm vergleicht
// beides für Teiler und Dividenden rund um alle Zweierpotenzen und die Ränder der Typen
Prüfung_Ergebnis
x64_prüfer_teilen_durch_konstanten_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    enum { TEILER_JE_ROUTINE = 16, FESTE = 12, MAX_TEILER = FESTE + 3 * 64 };
    static const struct { const char* name; g32 bits; w32 vorzeichen; } typen[] = {
        { "N8", 8, false }, { "N16", 16, false }, { "N32", 32, false }, { "N64", 64, false },
        { "G8", 8, true }, { "G16", 16, true }, { "G32", 32, true }, { "G64", 64, true },
    };
    static const n64 feste[FESTE] = { 5, 6, 7, 10, 11, 25, 100, 641, 1000, 1000003, 1000000007, 6700417 };

    const char* pfad = "e/qs_x64_teilen.sss";
    FILE* f = fopen(pfad, "wb");
    TEST_ANNAHME_IST_NICHT_NULL(f, "Quelltext lässt sich nicht schreiben");
    // `null` ist immer 0, aber das weiß der Ersteller nicht
    fprintf(f, "#import \"std/zeit.sss\".\nNull || () -> G64 { ergo ZeitBsMonoton() : 9000000000000000000. }\n");
    for (n64 ti = 0; ti < sizeof(typen) / sizeof(typen[0]); ++ti)
    {
        const char* typ = typen[ti].name;
        g32 bits = typen[ti].bits;
        w32 vorzeichen = typen[ti].vorzeichen;
        n64 maske = ~0ULL >> (64 - bits);
        n64 zahlen[MAX_TEILER * 2];
        g32 anzahl = 0;
        for (g32 k = 0; k < FESTE + 3 * bits; ++k)
        {
            n64 zahl = k < FESTE ? feste[k] : (1ULL << ((k - FESTE) / 3)) + (n64)((k - FESTE) % 3) - 1;
            zahlen[anzahl++] = zahl & maske;
            if (vorzeichen) zahlen[anzahl++] = (0 - zahl) & maske;
        }

        for (g32 k = 0; k < anzahl; ++k)
        {
            if (k % TEILER_JE_ROUTINE == 0)
            {
                fprintf(f, "Teile%s_%d || (x | %s; null | %s) -> G32\n{\n    f | G32 = 0. t | %s = 1.\n",
                    typ, k / TEILER_JE_ROUTINE, typ, typ, typ);
            }
            if (zahlen[k] != 0)
            {
                fprintf(f, "    t = null +%% (");
                qs_x64_zahl_schreiben(f, typ, zahlen[k], bits, vorzeichen);
                fprintf(f, "). wenn x : (");
                qs_x64_zahl_schreiben(f, typ, zahlen[k], bits, vorzeichen);
                fprintf(f, ") != x : t ∨ x %% (");
                qs_x64_zahl_schreiben(f, typ, zahlen[k], bits, vorzeichen);
                fprintf(f, ") != x %% t { f += 1. #ausgabe t. #ausgabe x. }\n");
            }
            if (k % TEILER_JE_ROUTINE == TEILER_JE_ROUTINE - 1 || k == anzahl - 1)
            {
                fprintf(f, "    ergo f.\n}\n");
            }
        }

        fprintf(f, "Alle%s || (null | %s) -> G32\n{\n    f | G32 = 0.\n    w | [%d]%s = { ", typ, typ, anzahl, typ);
        for (g32 k = 0; k < anzahl; ++k)
        {
            if (k > 0) fprintf(f, "; ");
            qs_x64_zahl_schreiben(f, typ, zahlen[k], bits, vorzeichen);
        }
        fprintf(f, " }.\n    für i | 0..%d\n    {\n", anzahl);
        for (g32 k = 0; k < anzahl; k += TEILER_JE_ROUTINE)
        {
            fprintf(f, "        f += Teile%s_%d(w[i]; null).\n", typ, k / TEILER_JE_ROUTINE);
        }
        fprintf(f, "    }\n    ergo f.\n}\n");
    }
    fprintf(f, "Ausführen || () -> G32\n{\n    null | G64 = Null().\n    f | G32 = 0.\n");
    for (n64 ti = 0; ti < sizeof(typen) / sizeof(typen[0]); ++ti)
    {
        fprintf(f, "    f += Alle%s(%s(null)).\n", typen[ti].name, typen[ti].name);
    }
    fprintf(f, "    wenn f > 0 { ergo 1. }\n    ergo 42.\n}\n");
    fclose(f);

    BIS_datei_t datei = {0};
    TEST_ANNAHME(schöpfer->bs.DateiEinlesen(bis_text((char*)pfad), &datei), "Quelltext lässt sich nicht lesen");
    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text((char*)pfad), datei.inhalt, SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "IR fehlgeschlagen");
        g32 nat_code = -1;
        char nat_str[1024];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_teilen.exe";
#else
        const char* exe = "e/qs_x64_teilen";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_TXTGL("", nat_str, "Teiler und Dividend, bei denen Konstante und DIV verschieden rechnen");
        TEST_ANNAHME_GL_G32(42, nat_code, "Natives Programm muss 42 liefern");
    }

    bis_bs_datei_freigeben(&schöpfer->bs, &datei);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_debug_ausgabe_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    const char* quelle =
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Punkt || schablone { x | G32. y | D64. }\n"
        "Form || variante {\n"
        "    Leer.\n"
        "    Kreis | D32.\n"
        "    Paar | (G32; Text).\n"
        "    Rechteck | { breite | D64. höhe | D64. }.\n"
        "}\n"
        "Knoten || schablone { wert | G32. nächster | Option[*Knoten]. }\n"
        "KnotenHilfe || (x | Option[*Knoten]) {}\n"
        "Zähler || vertrag { Stand || (*ego) -> G32. }\n"
        "impl Zähler für Punkt { Stand || (*ego) -> G32 { ergo ego/x. } }\n"
        "Verdopple || (x | G32) -> G32 { ergo x * 2. }\n"
        "Ausführen || () -> G32 {\n"
        "    p | Punkt = { /x = 1; /y = 2,5 }.\n"
        "    #ausgabe p\n"
        "    #ausgabe &p\n"
        "    #ausgabe 2,0\n"
        "    #ausgabe »a\\nb\\tc\\\\d«\n"
        "    #ausgabe nichts\n"
        "    g128 | G128 = -170141183460469231731687303715884105727.\n"
        "    a | [2]Punkt = { { /x = 1; /y = 2,0 }; { /x = 3; /y = 4,5 } }.\n"
        "    s | []Punkt = { /daten = a/daten; /länge = 1 }.\n"
        "    #ausgabe a\n"
        "    #ausgabe s\n"
        "    #ausgabe Form/Leer\n"
        "    #ausgabe Form/Kreis(3,14)\n"
        "    #ausgabe Form/Paar(7; »Hi«)\n"
        "    #ausgabe Form/Rechteck { /breite = 1,0; /höhe = 2,5 }\n"
        "    #ausgabe Option[*Punkt]/Etwas(&p)\n"
        "    #ausgabe Option[*Punkt]/Nichts\n"
        "    #ausgabe Option[G128]/Etwas(g128)\n"
        "    dz | *dyn Zähler = &p.\n"
        "    #ausgabe dz\n"
        "    rf | (G32) -> G32 = Verdopple.\n"
        "    #ausgabe rf\n"
        "    k | Knoten = { /wert = 5; /nächster = /Nichts }.\n"
        "    k/nächster = /Etwas(&k).\n"
        "    #ausgabe k\n"
        "    ergo 0.\n"
        "}\n";

    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_debug_ausgabe.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Debug-Ausgabe-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        TEST_ANNAHME(vm_erg.erfolgreich, "VM-Ausführung fehlgeschlagen");
        char vm_str[4096];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[4096];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_debug_ausgabe.exe";
#else
        const char* exe = "e/qs_x64_debug_ausgabe";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "Natives Executable muss Exit-Code 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Native Debug-Ausgabe muss exakt der VM entsprechen");
        TEST_ANNAHME(strstr(nat_str, "{ /x = 1; /y = 2,5 }\n") != NULL, "Strukturierte Schablonen-Ausgabe fehlt");
        TEST_ANNAHME(strstr(nat_str, "/Rechteck { /breite = 1,0; /höhe = 2,5 }\n") != NULL, "Varianten-Ausgabe fehlt");
        TEST_ANNAHME(strstr(nat_str, "&…") != NULL, "Tiefenlimit bei zyklischem Zeiger fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_stdlib_stufe1_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "Zähler || schablone { i | G32. n | G32. }\n"
        "impl Kern/Iterator für Zähler {\n"
        "    Element || typ = G32.\n"
        "    Nächstes || (*ego) -> Kern/Option[G32] {\n"
        "        wenn ego/i >= ego/n { ergo /Nichts. }\n"
        "        w | G32 = ego/i.\n"
        "        ego/i += 1.\n"
        "        ergo /Etwas(w).\n"
        "    }\n"
        "}\n"
        "Block || schablone { werte | [4]G64. }\n"
        "impl Kern/MitIndex[N64] für Block {\n"
        "    Element || typ = G64.\n"
        "    Index || (*ego; k | N64) -> *G64 { ergo &ego/werte[k]. }\n"
        "}\n"
        "Halb || (x | G64) -> Kern/Option[G64] {\n"
        "    wenn x % 2 != 0 { ergo /Nichts. }\n"
        "    ergo /Etwas(x : 2).\n"
        "}\n"
        "RechneOpt || (x | G64) -> Kern/Option[G64] {\n"
        "    a |= Halb(x) oder_ergo.\n"
        "    ergo /Etwas(a + 5).\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    ## H1: Speicher-Intrinsics\n"
        "    p1 | [8]N8.\n"
        "    p2 | [8]N8.\n"
        "    SpeicherSetzen(p1/daten; 7; 8).\n"
        "    SpeicherKopieren(p2/daten; p1/daten; 8).\n"
        "    annahme(SpeicherVergleichen(p1/daten; p2/daten; 8) == 0).\n"
        "    ## H2: MitIndex\n"
        "    bl | Block.\n"
        "    bl[0] = 10. bl[1] = 20. bl[1] += 5.\n"
        "    ## H3: Iterator in für\n"
        "    sum | G64 = 0.\n"
        "    z | Zähler = { /i = 1; /n = 5 }.\n"
        "    für x | z { sum += G64(x). }\n"
        "    ## H5: Option oder_ergo\n"
        "    weiche RechneOpt(20) { /Etwas(w) => { sum += w. } /Nichts => { unerreichbar. } }\n"
        "    weiche RechneOpt(21) { /Nichts => { sum += 1. } /Etwas(*) => { unerreichbar. } }\n"
        "    ## Stufe 1: Haldenwirt + typisiertes Feld\n"
        "    feld; f |= FeldAnfordern(G64; 3).\n"
        "    annahme(f == Fehler/KeinFehler).\n"
        "    final FeldFreigeben(feld).\n"
        "    feld[0] = bl[0]. feld[1] = bl[1]. feld[2] = sum.\n"
        "    AusgabeZeile(»sum={}; feld={},{},{}«; sum; feld[0]; feld[1]; feld[2]).\n"
        "    ergo 0.\n"
        "}\n";

    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_stdlib_stufe1.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Stufe 1 x64-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "Stufe 1 VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf, .fremd = fremd };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(vm_erg.erfolgreich, "Stufe 1 VM-Ausführung fehlgeschlagen");
        char vm_str[512];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[512];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_stdlib_stufe1.exe";
#else
        const char* exe = "e/qs_x64_stdlib_stufe1";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Stufe 1 natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "Stufe 1 natives Executable muss 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Stufe 1 native Ausgabe muss exakt der VM entsprechen");
        TEST_ANNAHME_TXTGL("sum=26; feld=10,25,26\n", nat_str, "Stufe 1 erwartete Ausgabe");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_mit_block_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "EA   || #import \"std/ea.sss\".\n"
        "mit Kern.\n"
        "\n"
        "Rahmen || schablone\n"
        "{\n"
        "    id | G32.\n"
        "}\n"
        "impl MitRahmen für Rahmen\n"
        "{\n"
        "    Beende || (*ego)\n"
        "    {\n"
        "        EA/Ausgabe(»-{} «; ego/id).\n"
        "    }\n"
        "}\n"
        "\n"
        "Öffne || (id | G32) -> Rahmen\n"
        "{\n"
        "    EA/Ausgabe(»+{} «; id).\n"
        "    ergo { /id = id }.\n"
        "}\n"
        "\n"
        "OptÖffne || (aktiv | Bool; id | G32) -> Option[Rahmen]\n"
        "{\n"
        "    wenn ¬aktiv { ergo /Nichts. }\n"
        "    ergo /Etwas(Öffne(id)).\n"
        "}\n"
        "\n"
        "Umhülle || (r | ?R | MitRahmen)\n"
        "{\n"
        "    mit x |= r { EA/Ausgabe(»G «). }\n"
        "}\n"
        "\n"
        "Früh || () -> G32\n"
        "{\n"
        "    mit Öffne(10)\n"
        "    {\n"
        "        mit r |= Öffne(20)\n"
        "        {\n"
        "            r/id = 21.\n"
        "            ergo 7.\n"
        "        }\n"
        "    }\n"
        "}\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    mit Öffne(1)\n"
        "    {\n"
        "        final EA/Ausgabe(»F «).\n"
        "        mit OptÖffne(unwahr; 2) { EA/Ausgabe(»NIE «). }\n"
        "        mit o | Rahmen = OptÖffne(wahr; 3) { o/id = 4. }\n"
        "    }\n"
        "    annahme(Früh() == 7).\n"
        "    für i | 1..=2\n"
        "    {\n"
        "        mit Öffne(30 + i)\n"
        "        {\n"
        "            wenn i == 1 { weiter. }\n"
        "            raus.\n"
        "        }\n"
        "    }\n"
        "    a | Rahmen = { /id = 50 }.\n"
        "    d | *dyn MitRahmen = &a.\n"
        "    mit d { EA/Ausgabe(»D «). }\n"
        "    g | Rahmen = { /id = 60 }.\n"
        "    Umhülle(g).\n"
        "    EA/Ausgabe(»\\n«).\n"
        "    ergo 0.\n"
        "}\n";

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_x64_mit_block.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "mit-Block x64-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "mit-Block VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf, .fremd = fremd };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(vm_erg.erfolgreich, "mit-Block VM-Ausführung fehlgeschlagen");
        char vm_str[512];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[512];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_mit_block.exe";
#else
        const char* exe = "e/qs_x64_mit_block";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "mit-Block natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "mit-Block natives Executable muss 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "mit-Block native Ausgabe muss exakt der VM entsprechen");
        TEST_ANNAHME_TXTGL("+1 +3 -4 F -1 +10 +20 -21 -10 +31 -31 +32 -32 D -50 G -60 \n", nat_str,
            "mit-Block erwartete LIFO-Ausgabe");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_einbettung_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "#import \"std/kern.sss\".\n"
        "EA || #import \"std/ea.sss\".\n"
        "Benannt || vertrag { MAX | G32. Name || (*ego) -> G32. Doppelt || (*ego) -> G32 { ergo ego/Name() * 2. } }\n"
        "Unter || vertrag | Benannt { Mehr || (*ego) -> G32 { ergo ego/Name() + 1. } }\n"
        "Viel || vertrag\n"
        "{\n"
        "    F || (*ego; n | G32 = 7; rest | ..G32) -> (G32; G32).\n"
        "    W || (ego) -> G32.\n"
        "    Null || (*ego; ?T | typ) -> T.\n"
        "}\n"
        "Basis || schablone { x | G32. y | G32. }\n"
        "impl Benannt für Basis\n"
        "{\n"
        "    MAX | G32 = 9.\n"
        "    Name || (*ego) -> G32 { ergo ego/x. }\n"
        "    Doppelt || (*ego) -> G32 { ergo ego/x * 100. }\n"
        "}\n"
        "impl Viel für Basis\n"
        "{\n"
        "    F || (*ego; n | G32 = 7; rest | ..G32) -> (G32; G32) { ergo ego/x + n; G32(rest/länge). }\n"
        "    W || (ego) -> G32 { ergo ego/y. }\n"
        "    Null || (*ego; ?T | typ) -> T { erg | T. ergo erg. }\n"
        "}\n"
        "impl Gleich für Basis { IstGleich || (*ego; andere | *Ego) -> Bool { ergo ego/x == andere/x. } }\n"
        "impl MultiplizierbarMit[G32] für Basis { Ausgabe | typ = G32. MultipliziereMit || (*ego; n | G32) -> G32 { ergo ego/x * n. } }\n"
        "impl Basis { STD | G32 = 5. Summe || (a | G32; b | G32) -> G32 { ergo a + b. } }\n"
        "Mitte || schablone { w | G32. mit basis | Basis. }\n"
        "Ab || schablone { mit mitte | Mitte. z | G32. }\n"
        "impl Unter für Ab { }\n"
        "Eigen || schablone { mit basis | Basis. z | G32. }\n"
        "impl Benannt für Eigen { MAX | G32 = 1. Name || (*ego) -> G32 { ergo 1000 + ego/z. } }\n"
        "Zeig || (b | *dyn Benannt) -> G32 { ergo b/Name() + b/Doppelt(). }\n"
        "Schranke || (b | *?T | Benannt) -> G32 { ergo b/Name() + T/MAX. }\n"
        "Viele || (v | *?T | Viel) { a; b |= v/F(2; 3; 4). c; d |= v/F(). EA/Ausgabe(»{} {} {} {} {} {}\\n«; a; b; c; d; v/W(); v/Null(G32)). }\n"
        "Reihe || schablone { bis | G32. jetzt | G32. }\n"
        "impl Iterator für Reihe\n"
        "{\n"
        "    Element | typ = G32.\n"
        "    Nächstes || (*ego) -> Option[G32]\n"
        "    {\n"
        "        wenn ego/jetzt >= ego/bis { ergo /Nichts. }\n"
        "        ego/jetzt = ego/jetzt + 1.\n"
        "        ergo /Etwas(ego/jetzt).\n"
        "    }\n"
        "}\n"
        "Benannte || schablone { mit reihe | Reihe. name | Text. }\n"
        "Box[T] || schablone { w | T. }\n"
        "Lesbar[T] || vertrag { Setze || (*ego; w | T) -> T. }\n"
        "impl[T] Lesbar[T] für Box[T] { Setze || (*ego; w | T) -> T { ego/w = w. ergo ego/w. } }\n"
        "Fach[T] || schablone { mit box | Box[T]. n | G32. }\n"
        "Leg || (l | *dyn Lesbar[G32]) -> G32 { ergo l/Setze(11). }\n"
        "Muster || (a | Ab) -> G32\n"
        "{\n"
        "    ergo weiche a { { /x = 2; .. } => 20. { /x; /w = 1; .. } => x * 7. _ => 0. }.\n"
        "}\n"
        "Farbe || variante { Rot. Grün. Kreis | G32. Rechteck | { b | G32. h | G32. }. }\n"
        "impl Farbe { FEST | G32 = 42. Neu || (n | G32) -> Farbe { ergo Farbe/Kreis(n). } }\n"
        "mit Farbe.\n"
        "Zahl || (f | Farbe = Rot) -> G32\n"
        "{\n"
        "    ergo weiche f { /Rot => 1. /Grün => 2. /Kreis(r) => r. /Rechteck { /b = b; /h = h } => b * h. }.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | Ab = { /x = 3; /y = 5; /w = 1; /z = 4 }.\n"
        "    e | Eigen = { /x = 3; /y = 5; /z = 4 }.\n"
        "    EA/Ausgabe(»{} {} {} {}\\n«; Zeig(&a); Schranke(&a); Zeig(&e); Schranke(&e)).\n"
        "    EA/Ausgabe(»{} {} {} {}\\n«; a/Doppelt(); a/Mehr(); Benannt/Name(&a); Ab/MAX + Ab/STD + Ab/Summe(1; 2)).\n"
        "    Viele(&a).\n"
        "    b |= a. b/z = 9.\n"
        "    EA/Ausgabe(»{} {} {}\\n«; a == b; a != b; a * 14).\n"
        "    r | Benannte = { /bis = 3; /name = »r« }.\n"
        "    für i | r { EA/Ausgabe(»{} «; i). }\n"
        "    f | Fach[G32] = { /w = 6; /n = 1 }.\n"
        "    EA/Ausgabe(»{} {} {}\\n«; Leg(&f); f/w; Muster(a)).\n"
        "    EA/Ausgabe(»{} {} {} {} {} {}\\n«; Zahl(); Zahl(Grün); Zahl(Kreis(5)); Zahl(Rechteck { /b = 3; /h = 4 }); FEST; Zahl(Neu(6))).\n"
        "    ergo 0.\n"
        "}\n";

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_x64_einbettung.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Einbettung x64-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "Einbettung VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf, .fremd = fremd };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(vm_erg.erfolgreich, "Einbettung VM-Ausführung fehlgeschlagen");
        char vm_str[512];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[512];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_einbettung.exe";
#else
        const char* exe = "e/qs_x64_einbettung";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Einbettung natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "Einbettung natives Executable muss 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Einbettung native Ausgabe muss exakt der VM entsprechen");
        TEST_ANNAHME_TXTGL("303 12 3012 1005\n300 4 3 17\n5 2 10 0 5 0\nwahr unwahr 42\n1 2 3 11 11 21\n1 2 5 12 42 6\n", nat_str,
            "Einbettung: falsche Ausgabe");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_vereinigung_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;

    static const char* quelle =
        "Speicher || #import \"std/speicher.sss\".\n"
        "Selbst   || #import \"std/selbst.sss\".\n"
        "mit Speicher/{TypGröße; TypAusrichtung}.\n"
        "\n"
        "ZahlBits || vereinigung { ganz | N32. komma | D32. bytes | [4]N8. }\n"
        "Vek2F    || schablone { x, y | D32. }\n"
        "Vek2     || vereinigung { mit xy | Vek2F. e | [2]D32. }\n"
        "Behälter[A; B] || vereinigung { a | A. b | B. }\n"
        "\n"
        "EinsBits || () -> ZahlBits { ergo { /komma = 1,0 }. }\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    z | ZahlBits = { /komma = 1,0 }.\n"
        "    annahme(z/ganz == 16b3f800000).\n"
        "    #ausgabe z\n"
        "    ct | ZahlBits = #! EinsBits().\n"
        "    annahme(ct/ganz == 16b3f800000).\n"
        "    v | Vek2 = { /x = 2,0; /y = 5,0 }.\n"
        "    annahme(v/e[0] == 2,0 ∧ v/e[1] == 5,0).\n"
        "    b | Behälter[N64; N8] = { /a = 16bFFFFFFFFFFFFFFFF }.\n"
        "    b = { /b = 16b2a }.\n"
        "    annahme(b/a == 16b2a).\n"
        "    #ausgabe b\n"
        "    annahme(Selbst/HatFeld(ZahlBits; »komma«)).\n"
        "    ergo 0.\n"
        "}\n";

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_x64_vereinigung.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Vereinigung x64-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "Vereinigung VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf, .fremd = fremd };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(vm_erg.erfolgreich, "Vereinigung VM-Ausführung fehlgeschlagen");
        char vm_str[512];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[512];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_vereinigung.exe";
#else
        const char* exe = "e/qs_x64_vereinigung";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Vereinigung natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "Vereinigung natives Executable muss 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Vereinigung native Ausgabe muss exakt der VM entsprechen");
        TEST_ANNAHME(strstr(nat_str, "ZahlBits [00 00 80 3f]") != NULL, "Hex-Ausgabe für ZahlBits fehlt");
        TEST_ANNAHME(strstr(nat_str, "[2a 00 00 00 00 00 00 00]") != NULL, "Hex-Ausgabe für Behälter fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_typkonstanten_parität_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "#import \"std/ea.sss\".\n"
        "#import \"std/mathe.sss\".\n"
        "#import \"std/grafik/bild.sss\".\n"
        "#import \"std/zeit.sss\".\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    AusgabeZeile(»{}:{}:{}:{}«; G8/MIN; G8/MAX; N8/MAX; N8/BITS).\n"
        "    AusgabeZeile(»{}:{}:{}:{}«; G32/MIN; G32/MAX; N32/MAX; N64/MAX).\n"
        "    AusgabeZeile(»{}:{}«; G128/MIN; N128/MAX).\n"
        "    annahme(D32/MIN == -D32/MAX ∧ D32/MIN_POSITIV > 0,0 ∧ 1,0 + D32/EPSILON > 1,0).\n"
        "    annahme(D64/MIN == -D64/MAX ∧ D64/MIN_POSITIV > 0,0 ∧ 1,0 + D64/EPSILON > 1,0).\n"
        "    annahme(D64/UNENDLICH > D64/MAX ∧ D64/NEG_UNENDLICH < D64/MIN ∧ D64/NAN != D64/NAN).\n"
        "    annahme(D32/UNENDLICH > D32/MAX ∧ D32/NEG_UNENDLICH < D32/MIN ∧ D32/NAN != D32/NAN).\n"
        "    z | Vek3 = Vek3/X/Kreuz(Vek3/Y).\n"
        "    annahme(z == Vek3/Z ∧ Farbe/SCHWARZ/a == N8/MAX ∧ Farbe/TRANSPARENT/a == 0 ∧ Farbe/WEISS/r == N8/MAX).\n"
        "    annahme(Zeitspanne/NULL/nanos == 0 ∧ Zeitspanne/MIN/nanos == G64/MIN ∧ Zeitspanne/MAX/nanos == G64/MAX).\n"
        "    AusgabeZeile(»{}:{}:{}«; z/z; Farbe/SCHWARZ/a; D64/MANTISSE_BITS).\n"
        "    ergo 0.\n"
        "}\n";

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_opt_stufe_e stufen[2] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 si = 0; si < 2; ++si)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_x64_typkonstanten.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[si]);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Typkonstanten x64-IR fehlgeschlagen");

        SPF_backend_t vm = spf_vm_backend();
        void* vm_prog = vm.Übersetzen(&sp, modul, NULL);
        TEST_ANNAHME_IST_NICHT_NULL(vm_prog, "Typkonstanten VM-Übersetzung fehlgeschlagen");
        SPF_ausgabe_puffer_t vm_buf;
        bis_sf_init(&vm_buf);
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_optionen_t opt = { .ausgabe = NULL, .ausgabe_puffer = &vm_buf, .fremd = fremd };
        SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&sp, vm_prog, bis_text("Ausführen"), opt);
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(vm_erg.erfolgreich, "Typkonstanten VM-Ausführung fehlgeschlagen");
        char vm_str[512];
        n64 vn = bis_sf_anzahl(&vm_buf);
        for (n64 i = 0; i < vn && i < sizeof(vm_str) - 1; ++i) vm_str[i] = bis_sf_wert(&vm_buf, i);
        vm_str[vn < sizeof(vm_str) ? vn : sizeof(vm_str) - 1] = '\0';

        g32 nat_code = -1;
        char nat_str[512];
#if defined(_WIN32) || defined(WIN32)
        const char* exe = "e/qs_x64_typkonstanten.exe";
#else
        const char* exe = "e/qs_x64_typkonstanten";
#endif
        TEST_ANNAHME(
            qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &nat_code, nat_str, (g64)sizeof(nat_str)),
            "Typkonstanten natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, nat_code, "Typkonstanten natives Executable muss 0 liefern");
        TEST_ANNAHME_TXTGL(vm_str, nat_str, "Typkonstanten native Ausgabe muss exakt der VM entsprechen");
        TEST_ANNAHME(strstr(nat_str, "-128:127:255:8") != NULL, "G8/N8-Zeile fehlt");
        TEST_ANNAHME(strstr(nat_str, "-170141183460469231731687303715884105728:340282366920938463463374607431768211455") != NULL,
            "128-Bit-Zeile fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

static g32
qs_x64_zähle_wählen(SPF_ir_routine_t* r)
{
    g32 erg = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            erg += bis_sf_element(&b->anweisungen, ai)->op == SPF_IR_OP_WÄHLEN ? 1 : 0;
        }
    }
    return erg;
}

Prüfung_Ergebnis
x64_prüfer_wählen_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    // Die Routinen rufen sich selbst, damit sie niemand einbettet und ihre Argumente keine Konstanten werden
    const char* quelle =
        "#import \"std/ea.sss\".\n"
        "#import \"std/mathe.sss\".\n"
        "Größer || (a, b | G64; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Größer(a; b; n - 1). }\n"
        "    hoch | G64 = a. wenn b > hoch { hoch = b. } ergo hoch.\n"
        "}\n"
        "Zählt || (a | G64; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Zählt(a; n - 1). }\n"
        "    s | G64 = 10. t | G64 = 20. wenn a < 5 { s += 1. t = 0. } ergo s * 100 + t.\n"
        "}\n"
        "Gleich_ || (x, y | D64; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Gleich_(x; y; n - 1). }\n"
        "    e | G64 = 1. u | G64 = 1. k | G64 = 1. nk | G64 = 1.\n"
        "    wenn x == y { e = 2. } wenn x != y { u = 3. } wenn x < y { k = 4. } wenn ¬(x < y) { nk = 5. }\n"
        "    ergo e * 1000 + u * 100 + k * 10 + nk.\n"
        "}\n"
        "Schmal || (a | N8; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Schmal(a; n - 1). }\n"
        "    b | N8 = a. wenn a > 100 { b = a +% 200. } ergo G64(b).\n"
        "}\n"
        // Hier stirbt der gewählte Wert in der Auswahl, und sein Register wird zum Ziel
        "Nimmt || (x, y | D64; a, b | G64; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Nimmt(x; y; a; b; n - 1). }\n"
        "    p | G64 = a +% b. q | G64 = a -% b. s | G64 = p. wenn x == y { s = q. } ergo s *% 3.\n"
        "}\n"
        "Lässt || (x, y | D64; a, b | G64; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Lässt(x; y; a; b; n - 1). }\n"
        "    p | G64 = a +% b. q | G64 = a -% b. s | G64 = p. wenn x != y { s = q. } ergo s *% 3.\n"
        "}\n"
        "Teilt || (a, b | G64; n | G32) -> G64\n"
        "{\n"
        "    wenn n > 0 { ergo Teilt(a; b; n - 1). }\n"
        "    q | G64 = 0. wenn b != 0 { q = a : b. } ergo q.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    nan | D64 = D64/NAN.\n"
        "    AusgabeZeile(»{}:{}:{}«; Größer(3; 7; 1); Größer(7; 3; 1); Größer(-1; -2; 1)).\n"
        "    AusgabeZeile(»{}:{}«; Zählt(4; 1); Zählt(5; 1)).\n"
        "    AusgabeZeile(»{}:{}:{}«; Gleich_(1,0; 1,0; 1); Gleich_(1,0; 2,0; 1); Gleich_(nan; 1,0; 1)).\n"
        "    AusgabeZeile(»{}:{}«; Schmal(100; 1); Schmal(101; 1)).\n"
        "    AusgabeZeile(»{}:{}«; Teilt(12; 4; 1); Teilt(12; 0; 1)).\n"
        "    AusgabeZeile(»{}:{}:{}«; Nimmt(1,0; 1,0; 11; 4; 1); Nimmt(1,0; 2,0; 11; 4; 1); Nimmt(nan; 1,0; 11; 4; 1)).\n"
        "    AusgabeZeile(»{}:{}:{}«; Lässt(1,0; 1,0; 11; 4; 1); Lässt(1,0; 2,0; 11; 4; 1); Lässt(nan; 1,0; 11; 4; 1)).\n"
        "    ergo 0.\n"
        "}\n";
    const char* soll = "7:7:-1|1100:1020|2115:1341:1315|100:45|3:0|21:45:45|45:21:21";
    static const struct { SPF_sicherheits_modus_e modus; SPF_opt_stufe_e stufe; } fälle[] = {
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0 },
        { SPF_SICHERHEIT_RELEASE_SICHER, SPF_OPT_STUFE_O2 },
        { SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2 },
    };
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_wählen.exe";
#else
    const char* exe = "e/qs_x64_wählen";
#endif
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, schöpfer->bs, bis_text("e2e_x64_wählen.sss"), bis_text((char*)quelle), fälle[i].modus, fälle[i].stufe);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Wählen: IR fehlgeschlagen");
        g32 code = -1;
        char aus[512] = {0};
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &code, aus, (g64)sizeof(aus)),
            "Wählen: natives Bauen/Ausführen fehlgeschlagen");
        TEST_ANNAHME_GL_G32(0, code, "Wählen: Programm muss 0 liefern");
        char zeile[512];
        n64 k = 0;
        for (const char* z = aus; *z != '\0'; ++z)
        {
            if (*z != '\r' && (*z != '\n' || z[1] != '\0'))
            {
                zeile[k++] = *z == '\n' ? '|' : *z;
            }
        }
        zeile[k] = '\0';
        TEST_ANNAHME_TXTGL((char*)soll, zeile, "Auswahl und Sprung müssen dasselbe liefern");

        if (fälle[i].modus == SPF_SICHERHEIT_RELEASE_SCHNELL)
        {
            static const struct { const char* name; g32 wählen; } routinen[] = {
                { "Größer", 1 }, { "Zählt", 2 }, { "Gleich_", 4 }, { "Schmal", 1 },
                { "Nimmt", 1 }, { "Lässt", 1 },
                { "Teilt", 0 }, // Teilen darf nicht auf Verdacht laufen
            };
            for (size_t j = 0; j < sizeof(routinen) / sizeof(routinen[0]); ++j)
            {
                SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text((char*)routinen[j].name));
                TEST_ANNAHME_IST_NICHT_NULL(r, "Wählen: Routine fehlt");
                SPF_ir_routine_t* neu = spf_opt_routine_sprünge_ersetzen(&sp, r, fälle[i].modus);
                TEST_ANNAHME_GL_G32(routinen[j].wählen, qs_x64_zähle_wählen(neu), routinen[j].name);
                TEST_ANNAHME_GL_G32(0, qs_x64_zähle_wählen(r), "Das Modul selbst bleibt unverändert");
            }
        }
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
x64_prüfer_wählen_mit_überlauf_prüfen(SPF_schöpfer_t* schöpfer, X64_Prüfer* prüfer)
{
    (void)prüfer;
    // Der Aufruf in sich selbst verhindert das Einbetten. 120 + 7 = 127 passt gerade noch in G8, -121 - 7 = -128 auch
    const char* routinen =
        "Plus || (s, x | G8; b | Bool; n | G32) -> G8\n"
        "{\n"
        "    wenn n > 0 { ergo Plus(s; x; b; n - 1). }\n"
        "    r | G8 = s. wenn b { r = r + x. } ergo r.\n"
        "}\n"
        "Minus || (s, x | G8; b | Bool; n | G32) -> G8\n"
        "{\n"
        "    wenn n > 0 { ergo Minus(s; x; b; n - 1). }\n"
        "    r | G8 = s. wenn ¬b { r = r - x. } ergo r.\n"
        "}\n"
        "Davon || (s, x | G8; b | Bool; n | G32) -> G8\n" // zieht von x ab statt von s: das bleibt ein Sprung
        "{\n"
        "    wenn n > 0 { ergo Davon(s; x; b; n - 1). }\n"
        "    r | G8 = s. wenn b { r = x - r. } ergo r.\n"
        "}\n"
        "Mehr || (s | G8; b | Bool; n | G32) -> G8\n"
        "{\n"
        "    wenn n > 0 { ergo Mehr(s; b; n - 1). }\n"
        "    r | G8 = s. wenn b { r = r + 1. } ergo r.\n"
        "}\n"
        "Weniger || (s | G8; b | Bool; n | G32) -> G8\n"
        "{\n"
        "    wenn n > 0 { ergo Weniger(s; b; n - 1). }\n"
        "    r | G8 = s. wenn b { r = r - 1. } ergo r.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo G32(%s). }\n";
    enum { HÄLT_AN = -1000 };
    static const struct { char* aufruf; g32 soll; } fälle[] = {
        { "Plus(120; 7; wahr; 1) - Plus(120; 100; unwahr; 1)", 7 },
        { "Minus(-121; 7; unwahr; 1) + Minus(-121; 100; wahr; 1) * 0", -128 },
        { "Davon(1; 127; wahr; 1) - Davon(1; -128; unwahr; 1)", 125 },
        { "Mehr(126; wahr; 1) - Mehr(100; unwahr; 1)", 27 },
        { "Mehr(127; unwahr; 1)", 127 },
        { "Weniger(-127; wahr; 1) + Weniger(-128; unwahr; 1) * 0", -128 },
        { "Mehr(127; wahr; 1)", HÄLT_AN },
        { "Weniger(-128; wahr; 1)", HÄLT_AN },
        { "Plus(120; 8; wahr; 1)", HÄLT_AN },
        { "Minus(-121; 8; unwahr; 1)", HÄLT_AN },
        { "Davon(1; -128; wahr; 1)", HÄLT_AN },
    };
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_x64_wählen_überlauf.exe";
#else
    const char* exe = "e/qs_x64_wählen_überlauf";
#endif
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        char quelle[2048];
        snprintf(quelle, sizeof(quelle), routinen, fälle[i].aufruf);
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, schöpfer->bs, bis_text("e2e_x64_wählen_überlauf.sss"), bis_text(quelle),
            SPF_SICHERHEIT_RELEASE_SICHER, SPF_OPT_STUFE_O2);
        TEST_ANNAHME_IST_NICHT_NULL(modul, fälle[i].aufruf);
        static const struct { char* name; g32 wählen; g32 sprünge; } erwartet[] = {
            { "Plus", 1, 1 }, { "Minus", 1, 1 }, { "Davon", 0, 2 }, { "Mehr", 1, 1 }, { "Weniger", 1, 1 },
        };
        for (size_t j = 0; j < sizeof(erwartet) / sizeof(erwartet[0]); ++j)
        {
            SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text(erwartet[j].name));
            if (r != NULL)
            {
                SPF_ir_routine_t* neu = spf_opt_routine_sprünge_ersetzen(&sp, r, SPF_SICHERHEIT_RELEASE_SICHER);
                TEST_ANNAHME_GL_G32(erwartet[j].wählen, qs_x64_zähle_wählen(neu), erwartet[j].name);
                g32 sprünge = 0;
                for (n64 bi = 0; bi < bis_sf_anzahl(&neu->blöcke); ++bi)
                {
                    const SPF_ir_block_t* b = bis_sf_element(&neu->blöcke, bi);
                    sprünge += bis_sf_anzahl(&b->anweisungen) > 0 && bis_sf_letztes(&b->anweisungen)->op == SPF_IR_OP_VERZWEIGUNG ? 1 : 0;
                }
                TEST_ANNAHME_GL_G32(erwartet[j].sprünge, sprünge, erwartet[j].name);
            }
        }
        g32 code = 0;
        char aus[512] = {0};
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &schöpfer->bs, modul, exe, &code, aus, (g64)sizeof(aus)), fälle[i].aufruf);
        if (fälle[i].soll == HÄLT_AN)
        {
            TEST_ANNAHME_GL_G32(1, code, fälle[i].aufruf); // die Falle; umgebrochen wären es -128 oder 127
        }
        else
        {
            TEST_ANNAHME_GL_G32((n8)fälle[i].soll, (n8)code, fälle[i].aufruf); // Linux behält nur ein Byte
        }
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}
