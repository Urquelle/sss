#include <stdarg.h>
#include <stdlib.h>
#include "stdlib_prüfungen.h"

// Die Programme liegen als SSS-Dateien in t/stdlib/; jedes endet bei Erfolg mit der Ausgabe 1618
static BIS_text_t
qs_stdlib_datei_lesen(BIS_speicher_t* sp, const char* pfad)
{
    // Über das Betriebssystem-Modul: `fopen` kennt unter Windows keine Umlaute im Pfad
    BIS_betriebssystem_t bs = bis_bs();
    BIS_datei_t datei = {0};
    return bis_speicher_datei_einlesen(sp, &bs, bis_text((char*)pfad), &datei) ? datei.inhalt : bis_text("");
}

// Die Prüfungen dieses Abschnitts laufen in eigenen Prozessen nebeneinander: jede braucht eigene Dateinamen
static void
qs_stdlib_exe(char* ziel, size_t größe, const char* variante)
{
#if defined(_WIN32) || defined(WIN32)
    const char* endung = ".exe";
#else
    const char* endung = "";
#endif
    snprintf(ziel, größe, "e/qs_stdlib_%d_%s%s", qs_auswahl.nummer, variante, endung);
}

// Eine Variante des Programms: optimieren, in der VM ausführen, nativ bauen und ausführen
typedef struct QS_stdlib_variante_t QS_stdlib_variante_t;
struct QS_stdlib_variante_t
{
    BIS_speicher_t speicher; // eigene Arena, damit die Varianten nebeneinander laufen können
    SPF_ir_modul_t* modul;
    SPF_opt_stufe_e stufe;
    n64 max_schritte; // der VM
    w32 nur_nativ;
    w32 nativ_zuerst; // sonst zerlegt die VM breite Bündel, bevor der native Ersteller sie sieht
    char exe[64];
    Prüfung_Ergebnis erg;
};

// Endlich, damit eine Endlosschleife auffällt; das Rastern braucht mehr als die 10 Mio. der VM
#define QS_STDLIB_MAX_SCHRITTE        200000000ULL
#define QS_STDLIB_MAX_SCHRITTE_FASERN 4000000000ULL // rechnen auf allen Kernen zugleich

static Prüfung_Ergebnis
qs_stdlib_variante_vm_prüfen(QS_stdlib_variante_t* v)
{
    BIS_speicher_t* sp = &v->speicher;
    SPF_diagnostik_t* diag = spf_diagnostik(sp);
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(sp, v->modul, diag);
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_ausgabe_puffer_t puffer;
    bis_sf_init(&puffer);
    // »fremd«: der Standardwirt ruft das Betriebssystem
    SPF_backend_optionen_t opt = {.max_schritte = v->max_schritte, .ausgabe_puffer = &puffer, .fremd = spf_fremd_erstellen(sp)};
    SPF_backend_ergebnis_t erg = backend.Ausführen(sp, art, bis_text("Ausführen"), opt);
    spf_fremd_freigeben(opt.fremd);
    if (!erg.erfolgreich)
    {
        // Was das Programm noch schrieb, nennt die gescheiterte Prüfung
        for (n64 i = 0; i < bis_sf_anzahl(&puffer); ++i)
        {
            fputc(bis_sf_wert(&puffer, i), stderr);
        }
        fprintf(stderr, "%.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
        // Der Fehler selbst steht in d/std/prüf.sss, welche Prüfung es war, sagen die Aufrufer
        for (g32 i = 0; i < SPF_BACKEND_AUFRUFER && erg.fehler_aufrufer[i].zeile > 0; ++i)
        {
            SPF_backend_stelle_t s = erg.fehler_aufrufer[i];
            fprintf(stderr, "  gerufen bei %.*s:%d:%d\n", (int)s.datei.größe, s.datei.daten, s.zeile, s.spalte);
        }
    }
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");
    TEST_ANNAHME(erg.rückgabe_ganz == 0, "Programm muss auch in der VM mit 0 enden");
    TEST_ANNAHME(bis_sf_anzahl(&puffer) > 0, "VM-Ausgabe fehlt");
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
qs_stdlib_variante_nativ_prüfen(QS_stdlib_variante_t* v)
{
    BIS_speicher_t* sp = &v->speicher;
    BIS_betriebssystem_t bs = bis_bs();
    char ausgabe[1024] = {0};
    g32 code = -1;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(
        sp, &bs, v->modul, v->exe, &code, ausgabe, (g64)sizeof(ausgabe)), "Verknüpfen");
    if (code != 0)
    {
        fprintf(stderr, "%s endet mit %d: %s\n", v->exe, code, ausgabe);
    }
    // Ohne TEST_ANNAHME_GL_G32: dessen Meldungspuffer teilen sich alle Fäden
    TEST_ANNAHME(code == 0, "Natives Programm muss mit 0 enden");
    TEST_ANNAHME(strstr(ausgabe, "1618") != NULL, "Ausgabe fehlt");
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
qs_stdlib_variante_prüfen(QS_stdlib_variante_t* v)
{
    BIS_speicher_t* sp = &v->speicher;
    SPF_schöpfer_t schöpfer = spf_schöpfer(sp, sp, bis_bs());
    TEST_ANNAHME(
        spf_opt_modul_ausführen(sp, &schöpfer, v->modul, v->stufe, spf_diagnostik(sp), NULL), "Optimierung");
    if (v->nur_nativ)
    {
        return qs_stdlib_variante_nativ_prüfen(v);
    }
    Prüfung_Ergebnis erg = v->nativ_zuerst ? qs_stdlib_variante_nativ_prüfen(v) : qs_stdlib_variante_vm_prüfen(v);
    if (!erg.erfolg)
    {
        return erg;
    }
    if (v->nativ_zuerst)
    {
        return qs_stdlib_variante_vm_prüfen(v);
    }
    return qs_stdlib_variante_nativ_prüfen(v);
}

static void
qs_stdlib_variante_faden(void* kontext)
{
    QS_stdlib_variante_t* v = (QS_stdlib_variante_t*)kontext;
    v->erg = qs_stdlib_variante_prüfen(v);
}

#define QS_STDLIB_LÄUFE_MAX 3

typedef struct QS_stdlib_lauf_t
{
    SPF_sicherheits_modus_e modus;
    SPF_opt_stufe_e stufe;
    const char* name;
    w32 nur_nativ;
} QS_stdlib_lauf_t;

// Übersetzt das Programm einmal bis zur Semantik und senkt es je Variante. `nebeneinander`: jede Variante
// bekommt einen Faden; das geht nur, wenn sich mehrere Läufe des Programms nicht stören.
static Prüfung_Ergebnis
qs_stdlib_läufe_prüfen(
    const char* pfad, const QS_stdlib_lauf_t* läufe, g32 anzahl, w32 nebeneinander, w32 nativ_zuerst, n64 max_schritte)
{
    enum { ANZAHL = QS_STDLIB_LÄUFE_MAX };
    TEST_ANNAHME(anzahl <= ANZAHL, "Zu viele Läufe");
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_text_t quelltext = qs_stdlib_datei_lesen(&sp, pfad);
    TEST_ANNAHME(quelltext.größe > 0, "Prüfprogramm fehlt (aus dem Wurzelverzeichnis starten)");

    QS_x64_frontend_t frontend = {0};
    TEST_ANNAHME(qs_x64_frontend(&sp, bis_bs(), bis_text((char*)pfad), quelltext, &frontend), "Übersetzung bis zur Semantik");

    // Erst alle senken, dann starten: der Senker legt seine Diagnosen in der gemeinsamen Semantik ab
    QS_stdlib_variante_t varianten[ANZAHL] = {0};
    for (g32 i = 0; i < anzahl; ++i)
    {
        QS_stdlib_variante_t* v = &varianten[i];
        v->speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        v->stufe = läufe[i].stufe;
        v->nativ_zuerst = nativ_zuerst;
        v->nur_nativ = läufe[i].nur_nativ;
        v->max_schritte = max_schritte;
        qs_stdlib_exe(v->exe, sizeof(v->exe), läufe[i].name);
        v->modul = qs_x64_senken(&v->speicher, &frontend, läufe[i].modus);
        TEST_ANNAHME(v->modul != NULL, "IR fehlt");
    }

    BIS_faden_t fäden[ANZAHL] = {0};
    w32 gestartet[ANZAHL] = {0};
    for (g32 i = 0; i < anzahl; ++i)
    {
        gestartet[i] = nebeneinander && bis_bs_hat_fäden() &&
            bis_bs_faden_starten(&fäden[i], qs_stdlib_variante_faden, &varianten[i]);
        if (!gestartet[i])
        {
            qs_stdlib_variante_faden(&varianten[i]);
        }
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (gestartet[i])
        {
            bis_bs_faden_warten(&fäden[i]);
        }
    }

    // Die Meldung einer Prüfung ist fester Text und überlebt die Arena
    Prüfung_Ergebnis erg = prüfung_ergebnis_erfolg();
    for (g32 i = anzahl - 1; i >= 0; --i)
    {
        if (!varianten[i].erg.erfolg)
        {
            fprintf(stderr, "Variante %s fehlgeschlagen\n", läufe[i].name);
            erg = varianten[i].erg;
        }
        bis_speicher_arena_zerstören(&varianten[i].speicher);
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

static Prüfung_Ergebnis
qs_stdlib_varianten_prüfen(const char* pfad, w32 nebeneinander, w32 nativ_zuerst, n64 max_schritte)
{
    static const QS_stdlib_lauf_t läufe[] = {
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, "o0", false },
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2, "o2", false },
        { SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2, "schnell", false },
    };
    return qs_stdlib_läufe_prüfen(pfad, läufe, sizeof(läufe) / sizeof(läufe[0]), nebeneinander, nativ_zuerst, max_schritte);
}

static Prüfung_Ergebnis
qs_stdlib_programm_prüfen(const char* pfad)
{
    return qs_stdlib_varianten_prüfen(pfad, true, false, QS_STDLIB_MAX_SCHRITTE);
}

// Für Programme mit Zustand außerhalb ihres Prozesses (Fenster, Zwischenablage, Dateien, D3D12-Prüfschicht)
static Prüfung_Ergebnis
qs_stdlib_programm_nacheinander_prüfen(const char* pfad)
{
    return qs_stdlib_varianten_prüfen(pfad, false, false, QS_STDLIB_MAX_SCHRITTE);
}

Prüfung_Ergebnis
stdlib_prüfer_text_werte_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/text_werte.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_sammlungen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/sammlungen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_text_modul_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/text_modul.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_diff_syntax_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/diff_syntax.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_fasern_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const char* const programme[] = {
        "t/stdlib/faser.sss", "t/stdlib/faser_stapel.sss", "t/stdlib/faser_blockiert.sss",
        "t/stdlib/faser_rechnen.sss",
    };
    for (size_t i = 0; i < sizeof(programme) / sizeof(programme[0]); ++i)
    {
        Prüfung_Ergebnis erg = qs_stdlib_varianten_prüfen(programme[i], true, false, QS_STDLIB_MAX_SCHRITTE_FASERN);
        if (!erg.erfolg)
        {
            return erg;
        }
    }
    return prüfung_ergebnis_erfolg();
}

// Dieselben Prüfprogramme wie ohne Fasern, von t/stdlib/fasern/lauf.sss in einer gestartet. Nur die Läufe, die sich für
// Fasern unterscheiden: Windows sperrt den Port jeder Verbindung noch zwei Minuten und hat nur 16.384
static Prüfung_Ergebnis
qs_stdlib_in_fasern_prüfen(const char* const* namen, n64 anzahl)
{
    static const QS_stdlib_lauf_t läufe[] = {
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, "o0", false },
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2, "o2", true },
    };
    for (n64 i = 0; i < anzahl; ++i)
    {
        char pfad[128];
        snprintf(pfad, sizeof(pfad), "t/stdlib/fasern/%s.sss", namen[i]);
        Prüfung_Ergebnis erg =
            qs_stdlib_läufe_prüfen(pfad, läufe, sizeof(läufe) / sizeof(läufe[0]), true, false, QS_STDLIB_MAX_SCHRITTE_FASERN);
        if (!erg.erfolg)
        {
            fprintf(stderr, "%s\n", pfad);
            return erg;
        }
    }
    return prüfung_ergebnis_erfolg();
}

#define QS_IN_FASERN(ROUTINE, ...) \
    Prüfung_Ergebnis \
    ROUTINE(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer) \
    { \
        static const char* const namen[] = { __VA_ARGS__ }; \
        (void)schöpfer; \
        (void)prüfer; \
        return qs_stdlib_in_fasern_prüfen(namen, sizeof(namen) / sizeof(namen[0])); \
    }

QS_IN_FASERN(stdlib_prüfer_fasern_netz_prüfen, "netz", "netz_warten", "netz_ende")
QS_IN_FASERN(stdlib_prüfer_fasern_tls_prüfen, "tls", "tls_warten")
QS_IN_FASERN(stdlib_prüfer_fasern_http_prüfen, "http", "http_warten", "http_auftragnehmer", "http_auftragnehmer_warten")
QS_IN_FASERN(stdlib_prüfer_fasern_https_prüfen, "https", "https_auftragnehmer")
QS_IN_FASERN(stdlib_prüfer_fasern_http2_prüfen, "http2", "http2_warten", "http2_auftragnehmer", "http2_auftragnehmer_warten")
QS_IN_FASERN(stdlib_prüfer_fasern_websocket_prüfen, "websocket", "websocket_warten")

Prüfung_Ergebnis
stdlib_prüfer_system_modul_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/system_modul.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_generik_impl_tiefe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/generik_impl_tiefe.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_lange_ausdrücke_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/lange_ausdruecke.sss");
}

// Unter Windows ein unsichtbares Fenster, unter Linux eines, wenn ein X-Server antwortet (sonst »NichtUnterstützt«)
Prüfung_Ergebnis
stdlib_prüfer_fenster_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/fenster.sss");
}

// In der VM kommen die Argumente des Programms vom Ersteller, nicht vom Betriebssystem
Prüfung_Ergebnis
stdlib_prüfer_argumente_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_stdlib_argumente.sss"),
        bis_text("#import \"std/system.sss\". #import \"std/ea.sss\".\n"
                 "Ausführen || () -> G32 { a | []Text = Argumente(). für i | 0..a/länge { AusgabeZeile(»[{}]«; a[i]). } ergo 0. }\n"),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2);
    TEST_ANNAHME(modul != NULL, "IR fehlt");

    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_ausgabe_puffer_t puffer;
    bis_sf_init(&puffer);
    static char block[] = "programm\0eins\0\0zwei drei";
    SPF_backend_optionen_t opt = {
        .ausgabe_puffer = &puffer,
        .fremd = spf_fremd_erstellen(&sp),
        .argumente = {.daten = block, .größe = sizeof(block), .länge = sizeof(block)},
    };
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
    spf_fremd_freigeben(opt.fremd);
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

    static const char* const erwartet = "[programm]\n[eins]\n[]\n[zwei drei]\n";
    TEST_ANNAHME(bis_sf_anzahl(&puffer) == (n64)strlen(erwartet), "Argumente");
    for (size_t i = 0; i < strlen(erwartet); ++i)
    {
        TEST_ANNAHME(bis_sf_wert(&puffer, i) == erwartet[i], "Argumente");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// »Panik« und Speichermangel müssen in jedem Modus anhalten, anders als »annahme«
Prüfung_Ergebnis
stdlib_prüfer_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const struct { const char* quelltext; const char* meldung; } fälle[] = {
        { "Kern || #import \"std/kern.sss\".\n"
          "Ausführen || () -> G32 { t | Text = »selbst gebaut«. Kern/Panik(t). ergo 0. }\n",
          "selbst gebaut" },
        { "#import \"std/sammlung/liste.sss\".\n"
          "Ausführen || () -> G32 { l | Liste[G32]. l/Anhängen(1). w |= l/Entfernen(5). ergo w. }\n",
          "Stelle außerhalb der Liste" },
        { "#import \"std/sammlung/liste.sss\". #import \"std/speicher.sss\".\n"
          "Ausführen || () -> G32 { m | [32]N8. p | Pufferwirt = Pufferwirt/Neu(m).\n"
          "    l | Liste[G64] = Liste[G64]/Neu(&p). für i | 0..100 { l/Anhängen(G64(i)). } ergo 0. }\n",
          "kein Speicher" },
        { "#import \"std/text.sss\".\n"
          "Ausführen || () -> G32 { t | Text = »ab«. u | Text = t/Teiltext(1; 9). ergo G32(u/länge). }\n",
          "Teiltext" },
    };
    static const SPF_sicherheits_modus_e modi[] = { SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL };

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    char exe[64];
    qs_stdlib_exe(exe, sizeof(exe), "abbruch");
    BIS_betriebssystem_t bs = bis_bs();
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        for (size_t m = 0; m < sizeof(modi) / sizeof(modi[0]); ++m)
        {
            SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
                &sp, bs, bis_text("e/qs_stdlib_abbruch.sss"), bis_text((char*)fälle[i].quelltext),
                modi[m], SPF_OPT_STUFE_O2);
            TEST_ANNAHME(modul != NULL, "IR fehlt");

            SPF_diagnostik_t* diag = spf_diagnostik(&sp);
            SPF_backend_t backend = spf_vm_backend();
            void* art = backend.Übersetzen(&sp, modul, diag);
            TEST_ANNAHME(art != NULL, "VM-Übersetzung");
            SPF_backend_optionen_t opt = {.fremd = spf_fremd_erstellen(&sp)};
            SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
            spf_fremd_freigeben(opt.fremd);
            TEST_ANNAHME(!erg.erfolgreich, "VM muss anhalten");
            char meldung[256] = {0};
            snprintf(meldung, sizeof(meldung), "%.*s", (int)erg.fehler_text.größe, erg.fehler_text.daten);
            TEST_ANNAHME(strstr(meldung, fälle[i].meldung) != NULL, "VM meldet etwas anderes");

            char ausgabe[1024] = {0};
            g32 code = -1;
            TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(
                &sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)), "Verknüpfen");
            TEST_ANNAHME_GL_G32(1, code, "Natives Programm muss mit 1 enden");
            TEST_ANNAHME(strstr(ausgabe, fälle[i].meldung) != NULL, "Nativ fehlt die Meldung");
        }
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stdlib_prüfer_final_rückgabe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/final_rueckgabe.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_ergo_weiterreichen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    Prüfung_Ergebnis erg = qs_stdlib_programm_prüfen("t/stdlib/ergo_weiterreichen.sss");
    if (!erg.erfolg)
    {
        return erg;
    }

    BIS_betriebssystem_t bs = bis_bs();
#define QS_DREI "Drei || () -> (a | G32 = 0; b | G32 = 0; c | G32 = 0) { ergo 1; 2; 3. }\n"
    static const char* const fälle[][2] = {
        { QS_DREI "R || () -> (a | G32 = 0; b | G32 = 0) { ergo Drei(). }", "nicht 3 Werte weiterreichen" },
        { "M || () -> (a | G32 = 0; t | Text = »«) { ergo 1; »x«. }\n"
          "R || () -> (a | G32 = 0; b | G32 = 0) { ergo M(). }", "nicht kompatibel" },
        { "P || () -> (a | G32 = 0; b | G32 = 0) { ergo 1; 2. }\n"
          "R || () -> (a | G32; b | G32; c | G32) { ergo P(). }", "lässt die Rückgabe »c« aus" },
        { "F || () -> (a | [3]G32; b | G32) { f | [3]G32. ergo f; 1. }\n"
          "R || () -> (a | []G32 = {}; b | G32 = 0) { ergo F(). }", "nicht kompatibel" },
    };
#undef QS_DREI
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
    return prüfung_ergebnis_erfolg();
}

// `a, b | T` in Parameterlisten (sss-u2x1), feste Bool-Werte bleiben Bool (sss-vf2y)
Prüfung_Ergebnis
stdlib_prüfer_parameter_namen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    Prüfung_Ergebnis erg = qs_stdlib_programm_prüfen("t/stdlib/parameter_namen.sss");
    if (!erg.erfolg)
    {
        return erg;
    }

    BIS_betriebssystem_t bs = bis_bs();
    static const char* const fälle[][2] = {
        { "F || (a, b | G32) { }\nAusführen || () -> G32 { F(1). ergo 0. }\n", "Es fehlt »b«" },
        { "F || (a, a | G32) { }\nAusführen || () -> G32 { ergo 0. }\n", "'a' ist bereits vorhanden" },
        { "F || (a, b | Nirgends) { }\nAusführen || () -> G32 { ergo 0. }\n", "'Nirgends'" },
        { "F || (a, b | ..G32) { }\nAusführen || () -> G32 { ergo 0. }\n", "genau einen Namen" },
    };
    for (n64 i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stdlib_prüfer_generik_signatur_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    Prüfung_Ergebnis erg = qs_stdlib_programm_prüfen("t/stdlib/generik_signatur.sss");
    if (!erg.erfolg)
    {
        return erg;
    }

    // Auch ein vorgemerkter Rumpf wird geprüft
    BIS_betriebssystem_t bs = bis_bs();
    static const char* const quelltext =
        "Kiste[T] || schablone { inhalt | T. }\n"
        "Halter[T] || schablone { x | T. }\n"
        "impl[T] Kiste[T] { Neu || () -> Kiste[T] { ergo {}. } Lies || (*ego) -> T { ergo ego/inhalt. } }\n"
        "impl[T] Halter[T] { Gib || (*ego) -> G32 { z | G32 = »kein«. ergo z. } }\n"
        "impl[T] Kiste[T] { Halte || () -> Halter[T] { ergo {}. } }\n"
        "R || () { k | Kiste[G32] = Kiste[G32]/Neu(). }\n";
    TEST_ANNAHME(qs_fremd_meldet(bs, quelltext, "nicht kompatibel"), "Fehler im vorgemerkten Rumpf fehlt");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stdlib_prüfer_generik_grenzen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    Prüfung_Ergebnis erg = qs_stdlib_programm_prüfen("t/stdlib/generik_grenzen.sss");
    if (!erg.erfolg)
    {
        return erg;
    }

    // Endlose Ausprägungen sind ein Fehler, kein Absturz
    BIS_betriebssystem_t bs = bis_bs();
    static const char* const fälle[] = {
        // Eigene Signatur mit immer tieferem Typ
        "K[T] || schablone { x | T. }\n"
        "impl[T] K[T] { V || (*ego) -> K[K[T]] { ergo {}. } }\n"
        "R || () { k | K[G32]. }\n",
        // Zwei Typen im Wechsel
        "A[T] || schablone { x | T. }\nB[T] || schablone { y | T. }\n"
        "impl[T] A[T] { Zu || (*ego) -> B[A[T]] { ergo {}. } }\n"
        "impl[T] B[T] { Zu || (*ego) -> A[B[T]] { ergo {}. } }\n"
        "R || () { a | A[G32]. }\n",
        // Generische Routine, die sich mit tieferem Typ ruft
        "K[T] || schablone { x | T. }\n"
        "F || (x | ?T; n | G32) -> G32 { k | K[T] = { /x = x }. wenn n > 0 { ergo F(k; n - 1). } ergo n. }\n"
        "R || () { z |= F(1; 3). }\n",
        // Verzweigte Ketten hinter Zeigern: unendlich viele verschiedene Typen
        "H[T] || schablone { x | T. }\n"
        "Z[T] || schablone { x | T. a | *Z[Z[T]]. b | *Z[H[T]]. }\n"
        "R || () { z | Z[G32] = undefiniert. }\n",
        // Jede Ebene verdoppelt den Typ
        "P[A; B] || schablone { a | A. b | B. }\nK[T] || schablone { x | T. }\n"
        "impl[T] K[T] { D || (*ego) -> K[P[T; T]] { ergo {}. } }\n"
        "R || () { k | K[G32]. }\n",
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i], "Endlose generische Rekursion"), "Diagnose fehlt");
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stdlib_prüfer_mathe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/mathe.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_bit_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/bit.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_zufall_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/zufall.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_datum_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/datum.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_zeitplan_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/zeitplan.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_json_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/json.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_modulparameter_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/modulparameter.sss");
}

// Jedes Modul muss alles, was es braucht, selbst importieren, und `#lade` verbindet nur Teile eines Moduls
// (k/stdlib.md 1.1). Die Teile von Wieland prüft »Jedes Modul einzeln laden«
Prüfung_Ergebnis
stdlib_prüfer_module_einzeln_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const char* const module[] = {
        "atomar", "bit", "bündel", "c", "datei", "datum", "diff", "ea", "ersteller", "ersteller_statistik", "faser", "fenster", "hpack", "http", "idna", "json", "kern",
        "mathe", "mathe/rechteck", "netz", "parallel", "pfad", "prüf", "regex", "schreibtisch", "sammlung/algorithmen",
        "sammlung/gemeinsam", "sammlung/liste", "sammlung/menge", "sammlung/ring", "sammlung/tabelle",
        "selbst", "speicher", "syntax", "syntax/c", "syntax/go", "syntax/html", "syntax/js", "syntax/json", "syntax/python",
        "syntax/rust", "syntax/shell", "syntax/sprachen", "syntax/sql", "syntax/sss", "system", "system_gemeinsam", "text", "tls", "websocket", "zeit", "zeitplan", "zlib", "zufall",
        "grafik/bild", "grafik/bilddatei", "grafik/jpeg", "grafik/png", "grafik/d3d12", "grafik/einheit", "grafik/hlsl", "grafik/kennungsliste", "grafik/schrift",
        "grafik/software", "grafik/zeichner2d",
    };
    static const g32 anzahl = (g32)(sizeof(module) / sizeof(module[0]));
    for (g32 i = 0; i < anzahl; ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        char quelle[256];
        snprintf(quelle, sizeof(quelle),
            "M || #import \"std/%s.sss\".\nAusführen || () -> G32 { ergo 0. }\n", module[i]);
        QS_x64_frontend_t frontend = {0};
        w32 gut = qs_x64_frontend(&sp, bis_bs(), bis_text("e/qs_std_modul.sss"), bis_text(quelle), &frontend);
        TEST_ANNAHME(gut, (char*)module[i]);

        // Keine Datei, die ein eigenes Modul ist, kommt per #lade in ein anderes
        SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, bis_bs());
        char pfad[256];
        snprintf(pfad, sizeof(pfad), "d/std/%s.sss", module[i]);
        BIS_datei_t datei = {0};
        TEST_ANNAHME(spf_schöpfer_datei_einlesen(&lokal, &sp, bis_text(pfad), &datei), pfad);
        SPF_lexer_t* lexer = spf_lexer(&sp, bis_text(pfad), datei.inhalt);
        SYN_asb_t* asb = spf_syn_starten(spf_syntax(&lokal, bis_text(pfad), spf_lexer_starten(&lokal, lexer, 0)), 0);
        for (g32 k = 0; k < bis_feld_anzahl(asb->anweisungen); ++k)
        {
            const SYN_knoten_t* a = bis_feld_zgr_element(asb->anweisungen, k);
            for (g32 m = 0; a->herkunft != NULL && m < anzahl; ++m)
            {
                char anderes[256];
                snprintf(anderes, sizeof(anderes), "d/std/%s.sss", module[m]);
                TEST_ANNAHME(m == i || !bis_text_ist_gleich(a->herkunft->quelle, bis_text(anderes)), anderes);
            }
        }
        bis_speicher_arena_zerstören(&sp);
    }

    // Fehlt ein Name, nennt die Meldung das Modul, das ihn anbietet, nicht die Teildatei mit der Deklaration
    static const struct { const char* quelle; const char* abhilfe; } fehlend[] = {
        { "#import \"std/text.sss\".\nF || (o | Option[G32]) { }\n", "#import \"std/kern.sss\"" },
        { "#import \"std/json.sss\".\nF || (l | Liste[G32]) { }\n", "#import \"std/sammlung" },
        { "#import \"std/system.sss\".\nF || (n | CGanz) { }\n", "#import \"std/c.sss\"" },
        { "#import \"std/wieland.sss\".\nF || (b | Bild) { }\n", "#import \"std/grafik/bild.sss\"" },
        { "#lade \"std/wieland/palette.sss\"\n", "#import \"std/wieland.sss\"" },
        { "#lade \"std/text.sss\"\n", "#import \"std/text.sss\"" },
    };
    for (size_t i = 0; i < sizeof(fehlend) / sizeof(fehlend[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bis_bs(), fehlend[i].quelle, fehlend[i].abhilfe), (char*)fehlend[i].quelle);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stdlib_prüfer_lokal_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/lokal.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_lambdas_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/lambdas.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_generische_methoden_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/generische_methoden.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_methoden_an_literalen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/methoden_an_literalen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_überladung_module_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/überladung_module.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_dyn_obervertrag_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/dyn_obervertrag.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_gelieferte_verbunde_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/gelieferte_verbunde.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_ergebnisse_vor_schleife_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/ergebnisse_vor_schleife.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_netz_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/netz.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_ausgabe_fäden_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/ausgabe_faeden.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_netz_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/netz_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_https_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/https.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_https_auftragnehmer_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/https_auftragnehmer.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_hpack_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/hpack.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http2_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http2.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http2_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http2_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http2_auftragnehmer_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http2_auftragnehmer.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http2_auftragnehmer_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http2_auftragnehmer_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_tls_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/tls.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_tls_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/tls_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http_auftragnehmer_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http_auftragnehmer.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_http_auftragnehmer_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/http_auftragnehmer_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_websocket_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/websocket.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_websocket_warten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/websocket_warten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_schranken_methoden_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/schranken_methoden.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_prägen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/prägen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_anpassen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/anpassen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_closures_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/closures.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_modultypen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/modultypen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_modulmethoden_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/modulmethoden.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wenn_methoden_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wenn_methoden.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_anpassen_methoden_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/anpassen_methoden.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_speicherwirt_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/speicherwirt.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_pruef_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/pruef.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_bild_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/bild.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_zlib_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/zlib.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_entpackleser_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/entpackleser.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_bilddateien_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/bilddateien.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_pufferleser_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/pufferleser.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_ea_am_stück_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/ea_am_stück.sss");
}

// Baut die Dialoge des Systems, ohne sie zu zeigen
Prüfung_Ergebnis
stdlib_prüfer_schreibtisch_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/schreibtisch.sss");
}

// Rastern in kleine Ziele; unter Windows dazu eine Oberfläche an einem unsichtbaren Fenster
Prüfung_Ergebnis
stdlib_prüfer_grafik_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/grafik.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_zeichner2d_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/zeichner2d.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_schrift_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/schrift.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_flexarena_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/flexarena.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_aktionen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_aktionen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_feineingaben_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_feineingaben.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_aufklappen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_aufklappen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_rückmeldung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_rückmeldung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_medien_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_medien.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_inspektor_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_inspektor.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_pinnwand_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_pinnwand.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_richtext_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_richtext.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_richtexteditor_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_richtexteditor.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_pegel_kalender_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_pegel_kalender.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_zeichnen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_zeichnen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_komponenten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_komponenten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_segmente_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_segmente.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_eingaben_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_eingaben.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_datum_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_datum.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_kalenderebenen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_kalenderebenen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_farbe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_farbe.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_sperren_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_sperren.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_waehler_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_waehler.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_emoji_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_emoji.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_regler_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_regler.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_kuerzel_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_kuerzel.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_menue_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_menue.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_menue_unter_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_menue_unter.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_menue_kuerzel_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_menue_kuerzel.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_zugang_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_zugang.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_zugang_wuensche_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_zugang_wuensche.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bildschirmleser_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bildschirmleser.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_eingabemethode_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_eingabemethode.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_palette_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_palette.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_navigation_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_navigation.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_einblendung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_einblendung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_tour_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_tour.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_navigation_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_navigation.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_daten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_daten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_modulanweisungen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/modulanweisungen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_globale_reihenfolge_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/globale_reihenfolge.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_muster_sicht_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/muster_sicht.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_lade_und_import_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/lade_und_import.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_bidi_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/bidi.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_akzente_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/akzente.sss");
}

static Prüfung_Ergebnis
stdlib_prüfer_idna_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/idna.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_richtung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_richtung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_abzeichen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_abzeichen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_kacheln_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_kacheln.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_raster_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_raster.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_baum_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_baum.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_quer_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_quer.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_baum_ziehen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_baum_ziehen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_dateien_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_dateien.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_dateierkunder_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_dateierkunder.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_daten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_daten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_docking_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_docking.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_planung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_planung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_kurve_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_kurve.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_knoten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_knoten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_planung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_planung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_code_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_code.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_diff_md_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_diff_md.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_konsole_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_konsole.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_code_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_code.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_diagramme_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_diagramme.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_schaubilder_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_schaubilder.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_instrumente_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_instrumente.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_verteilungen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_verteilungen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_datei_laufwerke_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/datei_laufwerke.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_diagramm_tasten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_diagramm_tasten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_diagramme_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_diagramme.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_schichten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_schichten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_höhe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_höhe.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_tasten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_tasten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_kontrast_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_kontrast.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_ring_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_ring.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_berührung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_berührung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_blättern_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_blättern.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_tastatur_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_tastatur.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_hauptknopf_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_hauptknopf.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_formular_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_formular.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_grundteile_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_grundteile.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_grundebenen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_grundebenen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_meldungen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_meldungen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_system_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_system.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_vorgabe_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_vorgabe.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_bedienung_sprache_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_bedienung_sprache.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_cui_fehler_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_cui_fehler.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_cui_bedienung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_cui_bedienung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_cui_tasten_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_cui_tasten.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_cui_dateien_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_cui_dateien.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_cui_abfragen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_cui_abfragen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_cui_anordnung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_cui_anordnung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_mausrad_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_mausrad.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_textvorrat_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_textvorrat.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_anwendung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/wieland_anwendung.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_titelleiste_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/wieland_titelleiste.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_anwendung_text_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/wieland_anwendung_text.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_systemschriften_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/wieland_systemschriften.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_regex_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/regex.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_spuren_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_spuren.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_leinwand_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_leinwand.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_graphen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_graphen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_prüfwerkzeuge_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_pruefwerkzeuge.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_kreativ_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_kreativ.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_gespräch_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_gespraech.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_gespräch_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_gespraech.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_befunde_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_befunde.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_anfragen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_anfragen.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_anfragedatei_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/anfragedatei.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_rest_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_rest.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_betrieb_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_betrieb.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_assistent_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_assistent.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_befunde_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_befunde.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_wieland_lecks_betrieb_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/wieland_lecks_betrieb.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_bündel_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/bündel.sss");
}

// Zu 32 Byte: nativ mit AVX2 (wenn der Prozessor es kann), in der VM in Hälften
Prüfung_Ergebnis
stdlib_prüfer_bündel_breit_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_varianten_prüfen("t/stdlib/bündel_breit.sss", true, true, QS_STDLIB_MAX_SCHRITTE);
}

// Text, Bilder, Mischen und Mat4 rechnen mit Bündeln dasselbe wie mit einzelnen Zahlen
Prüfung_Ergebnis
stdlib_prüfer_bündel_nutzung_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/bündel_nutzung.sss");
}

// Derselbe Shader mit Bündeln auf der Softwaregrafikeinheit und auf D3D12 (WARP)
Prüfung_Ergebnis
stdlib_prüfer_bündel_shader_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/bündel_shader.sss");
}

// Interpreter gegen JIT mit Bündeln in Registern und gegen den JIT ohne SSE4.2. `stellen` > 0: zusätzlich an rund so
// vielen Stellen nach der erlaubten Schrittzahl aufhören. `läuft` erhält, ob das Programm bis zum Ende kommt
static Prüfung_Ergebnis
qs_bündel_jit_vergleichen(
    const char* name, BIS_text_t quelltext, SPF_sicherheits_modus_e modus, SPF_opt_stufe_e stufe, g32 stellen, w32* läuft)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bis_bs(), bis_text((char*)name), quelltext, modus, stufe);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    void* art = spf_vm_backend().Übersetzen(&sp, modul, spf_diagnostik(&sp));
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_backend_ergebnis_t ohne = {0};
    SPF_backend_ergebnis_t mit = {0};
    TEST_ANNAHME(qs_jit_gleich(art, 200000000ULL, true, &ohne, &mit), "JIT ohne SSE4.2 weicht ab");
    TEST_ANNAHME(qs_jit_gleich(art, 200000000ULL, false, &ohne, &mit), "JIT weicht ab");
#if defined(__x86_64__) || defined(_M_X64)
    TEST_ANNAHME(mit.jit_routinen > 0, "Der JIT hat nichts übersetzt");
#endif
    *läuft = ohne.erfolgreich;
    n64 gesamt = ohne.schritte_ausgeführt;
    for (n64 grenze = 1; stellen > 0 && grenze <= gesamt; grenze += gesamt / (n64)stellen + 1)
    {
        TEST_ANNAHME(qs_jit_gleich(art, grenze, false, &ohne, &mit), "JIT weicht nach einem Abbruch ab");
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stdlib_prüfer_bündel_jit_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    w32 läuft = false;
    Prüfung_Ergebnis erg = qs_bündel_jit_vergleichen("t/stdlib/bündel.sss",
        qs_stdlib_datei_lesen(&sp, "t/stdlib/bündel.sss"), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, 0, &läuft);
    TEST_ANNAHME(erg.erfolg && läuft, "bündel.sss, O0");
    erg = qs_bündel_jit_vergleichen("t/stdlib/bündel.sss",
        qs_stdlib_datei_lesen(&sp, "t/stdlib/bündel.sss"), SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2, 0, &läuft);
    TEST_ANNAHME(erg.erfolg && läuft, "bündel.sss, schnell");
    erg = qs_bündel_jit_vergleichen("t/stdlib/bündel_breit.sss",
        qs_stdlib_datei_lesen(&sp, "t/stdlib/bündel_breit.sss"), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2, 0, &läuft);
    TEST_ANNAHME(erg.erfolg && läuft, "bündel_breit.sss, O2");

    // Mehr Bündel als Register, im Kreis getauscht, über Aufrufe und einen Ausstieg (#ausgabe) hinweg
    static const char* const enge =
        "#import \"std/bündel.sss\".\n"
        "Bit || #import \"std/bit.sss\".\n"
        "Dreh || (a | D32x4; b | N8x16; k | N64) -> (D32x4; N8x16)\n"
        "{\n"
        "    wenn k == 0 { ergo a; b. }\n"
        "    x; y |= Dreh(a/Ordne({ 1; 2; 3; 0 }) + D32(k); b +% N8(k); k - 1).\n"
        "    ergo x - a * 0,25; y/Xoder(b).\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | D32x4 = { 1; 2; 3; 4 }. b | D32x4 = { 5; 6; 7; 8 }. c | D32x4 = { -1; 0,5; 9; 2 }.\n"
        "    d | N8x16 = N8x16/Alle(3). e | N8x16 = N8x16/Alle(250). f | N16x8 = N16x8/Alle(77).\n"
        "    g | G64x2 = { -5; 6 }. h | D64x2 = { 0,1; 0,2 }. k | G32x4 = { 1; -2; 3; -4 }.\n"
        "    l | G32x4 = { 9; 8; 7; 6 }. m | N64x2 = { 1; 2 }. n | G16x8 = G16x8/Alle(-3).\n"
        "    o | G8x16 = G8x16/Alle(5). p | D32x4 = D32x4/Alle(0,125). q | N32x4 = { 1; 2; 3; 4 }. r | N32x4 = N32x4/Alle(40).\n"
        "    s | D32 = 0. t | N64 = 0.\n"
        "    für i | N64(0)..60\n"
        "    {\n"
        "        z |= a. a = b. b = c. c = z * 0,5 + p + D32(i % 5).\n"
        "        y |= k. k = l -% y. l = y +% Bit/SchiebeRechts(l; G32(i % 40)). g = Bit/SchiebeRechts(g; G64(i % 3)).\n"
        "        m = Bit/SchiebeLinks(m; N64(i % 7)).\n"
        "        d = d/AddiereGesättigt(e)/Ordne({ 15; 14; 13; 12; 11; 10; 9; 8; 7; 6; 5; 4; 3; 2; 1; 0 }) -% N8(i). f = f +% d/ErweitereOben().\n"
        "        h = h * 1,5 - g[1] % 7. n = n *% 5. o = o/Max(-o). q = r +% q. r = (q > r)/Wähle(q; r).\n"
        "        d[3] = N8(i). s += a[2] - p[i % 4]. t += (d < e)/Anzahl() + (n == n/Abs())/Erste().\n"
        "        wenn i % 20 == 7 { #ausgabe c. #ausgabe k. }\n"
        "        wenn i % 9 == 4 { c; e = Dreh(c; e; i % 6). }\n"
        "    }\n"
        "    #ausgabe a. #ausgabe b. #ausgabe c. #ausgabe d. #ausgabe e. #ausgabe f. #ausgabe g. #ausgabe h. #ausgabe k.\n"
        "    #ausgabe l. #ausgabe m. #ausgabe n. #ausgabe o. #ausgabe p. #ausgabe q. #ausgabe r. #ausgabe s. #ausgabe t.\n"
        "    ergo 0.\n"
        "}\n";
    // Hinter der `weiche` steht eine Rückgabe ohne Wert; an ihr scheiterte bei Bündeln die Übersetzung der ganzen Routine.
    // Mit einer einzelnen Zahl übersetzt der JIT genauso viele Routinen.
    static const char* const ende[] = {
        "#import \"std/bündel.sss\".\n"
        "Wahl || (k | G32; v | N32x4) -> N32x4 { weiche k { 0 => { ergo v. } sonst => { ergo v +% v. } } }\n"
        "Ausführen || () -> G32 { v | N32x4 = N32x4/Alle(3). für i | 0..9 { v = Wahl(i % 2; v). } ergo 0. }\n",
        "#import \"std/bündel.sss\".\n"
        "Wahl || (k | G32; v | N32) -> N32 { weiche k { 0 => { ergo v. } sonst => { ergo v +% v. } } }\n"
        "Ausführen || () -> G32 { v | N32 = 3. für i | 0..9 { v = Wahl(i % 2; v). } ergo 0. }\n",
    };
    n64 übersetzt[2] = {0};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bis_bs(), bis_text("jit_bündel_ende.sss"), bis_text((char*)ende[i]),
            SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        void* art = spf_vm_backend().Übersetzen(&sp, modul, spf_diagnostik(&sp));
        SPF_backend_ergebnis_t ohne = {0};
        SPF_backend_ergebnis_t mit = {0};
        TEST_ANNAHME(art != NULL && qs_jit_gleich(art, 200000000ULL, false, &ohne, &mit), "JIT weicht ab");
        übersetzt[i] = mit.jit_routinen;
    }
    TEST_ANNAHME(übersetzt[0] == übersetzt[1], "Der JIT hat die Routine mit Bündeln nicht übersetzt");

    static const SPF_sicherheits_modus_e modi[] = { SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL };
    for (g32 i = 0; i < 2; ++i)
    {
        erg = qs_bündel_jit_vergleichen(
            "jit_bündel_enge.sss", bis_text((char*)enge), modi[i], SPF_OPT_STUFE_O2, 150, &läuft);
        if (!erg.erfolg) return erg;
        TEST_ANNAHME(läuft, "jit_bündel_enge.sss");
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Überlauf und Teilen durch 0 mitten in einer übersetzten Schleife: Meldung, Schrittzahl und Stand wie interpretiert
Prüfung_Ergebnis
stdlib_prüfer_bündel_jit_fallen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const struct { const char* typ; g32 bahnen; w32 mal; w32 dezimal; } arten[] = {
        { "G8", 16, false, false }, { "N8", 16, false, false }, { "G16", 8, true, false }, { "N16", 8, true, false },
        { "G32", 4, true, false },  { "N32", 4, true, false },  { "G64", 2, false, false }, { "N64", 2, false, false },
        { "D32", 4, false, true },  { "D64", 2, false, true },
    };
    // Bahn 1 scheitert zuerst. `w` wächst mit, sonst dauert es bei breiten Zahlen zu lange
    static const char* const plus = "v += w. v[1] += 1. w = w +% w.";
    static const char* const minus = "u -= w. u[1] -= 1. v = v/Max(u). w = w +% w.";
    static const char* const mal = "v = v * w. v[1] += 1.";
    static const char* const durch = "u -= w. v = v : u.";
    for (n64 i = 0; i < sizeof(arten) / sizeof(arten[0]); ++i)
    {
        const char* rechnungen[] = {
            arten[i].dezimal ? durch : plus, arten[i].dezimal ? NULL : minus, arten[i].mal ? mal : NULL };
        for (g32 k = 0; k < 3; ++k)
        {
            if (rechnungen[k] == NULL)
            {
                continue;
            }
            char quelle[1024] = {0};
            const char* t = arten[i].typ;
            char u[16] = "20";
            if (!arten[i].dezimal) snprintf(u, sizeof(u), "%s/MIN + 100", t);
            snprintf(quelle, sizeof(quelle),
                "#import \"std/bündel.sss\".\n"
                "Ausführen || () -> G32\n"
                "{\n"
                "    v | %sx%d = %sx%d/Alle(1). u | %sx%d = %sx%d/Alle(%s). w | %sx%d = %sx%d/Alle(2).\n"
                "    für i | 0..200 { %s }\n"
                "    #ausgabe v. #ausgabe u. #ausgabe w.\n"
                "    ergo 0.\n"
                "}\n",
                t, arten[i].bahnen, t, arten[i].bahnen, t, arten[i].bahnen, t, arten[i].bahnen,
                u, t, arten[i].bahnen, t, arten[i].bahnen, rechnungen[k]);
            w32 läuft = false;
            Prüfung_Ergebnis erg = qs_bündel_jit_vergleichen(
                "jit_bündel_falle.sss", bis_text(quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2, 12, &läuft);
            if (!erg.erfolg || läuft)
            {
                fprintf(stderr, "%s", quelle);
            }
            if (!erg.erfolg) return erg;
            TEST_ANNAHME(!läuft, "Die Rechnung muss scheitern");
            erg = qs_bündel_jit_vergleichen(
                "jit_bündel_falle.sss", bis_text(quelle), SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2, 0, &läuft);
            if (!erg.erfolg) return erg;
            TEST_ANNAHME(läuft != arten[i].dezimal, "Nur Teilen durch 0 scheitert auch ohne Prüfungen");
        }
    }
    return prüfung_ergebnis_erfolg();
}

// Jedes Modul unter d/std/wieland verspricht im Kopf, dass man es allein laden kann (sss-nlc.39). Mit `std/wieland.sss`
// fällt eine fehlende `#lade`-Zeile nicht auf, weil ein anderes Modul sie mitbringt.
enum { QS_WIELAND_MODULE_MAX = 256, QS_WIELAND_MODULE_TEILE = 4 };

typedef struct QS_wieland_module_t QS_wieland_module_t;
struct QS_wieland_module_t
{
    char namen[QS_WIELAND_MODULE_MAX][128];
    g32 anzahl;
    w32 zu_viele;
};

static void
qs_wieland_modul_merken(const char* name, w32 ist_verzeichnis, void* kontext)
{
    QS_wieland_module_t* module = (QS_wieland_module_t*)kontext;
    size_t länge = strlen(name);
    if (ist_verzeichnis || länge < 5 || strcmp(name + länge - 4, ".sss") != 0)
    {
        return;
    }
    if (module->anzahl == QS_WIELAND_MODULE_MAX || länge >= sizeof(module->namen[0]))
    {
        module->zu_viele = true;
        return;
    }
    memcpy(module->namen[module->anzahl++], name, länge + 1);
}

static int
qs_wieland_modul_vergleichen(const void* a, const void* b)
{
    return strcmp((const char*)a, (const char*)b);
}

// Übersetzt je Modul ein Programm bis zur Semantik. Das eigene `Selbst` darin darf mit keinem Import des Moduls
// zusammenstoßen. Jedes `QS_WIELAND_MODULE_TEILE`-te Modul ab `teil`, damit die Teile nebeneinander laufen
static Prüfung_Ergebnis
qs_wieland_module_einzeln_prüfen(g32 teil)
{
    static QS_wieland_module_t module;
    memset(&module, 0, sizeof(module));
    TEST_ANNAHME(bis_bs_verzeichnis_auflisten("d/std/wieland", qs_wieland_modul_merken, &module),
        "d/std/wieland fehlt (aus dem Wurzelverzeichnis starten)");
    TEST_ANNAHME(!module.zu_viele, "Zu viele Module oder zu langer Name");
    TEST_ANNAHME(module.anzahl >= QS_WIELAND_MODULE_TEILE, "Module fehlen");
    // Die Reihenfolge des Betriebssystems ist beliebig, die Teile müssen in jedem Prozess dieselben sein
    qsort(module.namen, (size_t)module.anzahl, sizeof(module.namen[0]), qs_wieland_modul_vergleichen);

    g32 fehlschläge = 0;
    for (g32 i = teil; i < module.anzahl; i += QS_WIELAND_MODULE_TEILE)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        char quelle[512];
        snprintf(quelle, sizeof(quelle),
            "#lade \"std/wieland/%s\"\n"
            "Selbst || #import \"std/selbst.sss\".\n"
            "Ausführen || () -> G32 { ergo 0. }\n",
            module.namen[i]);
        QS_x64_frontend_t frontend = {0};
        if (!qs_x64_frontend(&sp, bis_bs(), bis_text("e/qs_wieland_modul.sss"), bis_text(quelle), &frontend))
        {
            fehlschläge += 1;
            fprintf(stderr, "\nstd/wieland/%s lässt sich nicht einzeln laden:\n", module.namen[i]);
            if (frontend.semantik != NULL)
            {
                BIS_Feld(SPF_meldung_t) meldungen = frontend.semantik->diagnostik->meldungen;
                for (g32 k = 0; k < bis_feld_anzahl(meldungen); ++k)
                {
                    spf_diagnostik_meldung_ausgeben(*(SPF_meldung_t*)bis_feld_zgr_element(meldungen, k), stderr);
                }
            }
        }
        bis_speicher_arena_zerstören(&sp);
    }
    TEST_ANNAHME(fehlschläge == 0, "Modul lässt sich nicht einzeln laden");
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
stdlib_prüfer_wieland_module_einzeln_0_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_wieland_module_einzeln_prüfen(0);
}

static Prüfung_Ergebnis
stdlib_prüfer_wieland_module_einzeln_1_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_wieland_module_einzeln_prüfen(1);
}

static Prüfung_Ergebnis
stdlib_prüfer_wieland_module_einzeln_2_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_wieland_module_einzeln_prüfen(2);
}

static Prüfung_Ergebnis
stdlib_prüfer_wieland_module_einzeln_3_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_wieland_module_einzeln_prüfen(3);
}

Prüfung_Ergebnis
stdlib_prüfer_hlsl_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_prüfen("t/stdlib/hlsl.sss");
}

Prüfung_Ergebnis
stdlib_prüfer_d3d12_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    return qs_stdlib_programm_nacheinander_prüfen("t/stdlib/d3d12.sss");
}

// Was sich nicht nach HLSL übersetzen lässt, meldet der Ersteller mit Fundstelle
Prüfung_Ergebnis
stdlib_prüfer_hlsl_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* sss_exe = "e/sss.exe";
#else
    const char* sss_exe = "e/sss";
#endif
    const struct { const char* vorher; const char* feld; const char* rumpf; const char* meldung; } fälle[] = {
        {"R || (n | G32) -> G32 { wenn n > 0 { ergo R(n - 1). } ergo 0. }", "a | D32.", "x | G32 = R(3).", "Rekursion"},
        {"", "a | D32.", "t | Text = \xC2\xBBx\xC2\xAB.", "'Text'"},
        {"", "a | D32.", "ego/a = 1.", "unver\xC3\xA4nderlich"},
        {"g | D32 = 1.", "a | D32.", "x | D32 = g.", "globale Variablen"},
        {"", "a | D32.", "x | D64 = 1,0.", "'D64'"},
        {"", "a | N8.", "", "8, 16 und 128 Bit"},
        {"", "a | D32.", "z | *D32 = &ego/a.", "nur als Argument"},
        {"", "a | D32.", "#ausgabe 1", "Diese Anweisung"},
        {"", "a | N8x16.", "", "nur B\xC3\xBCndel mit vier Bahnen"},
        {"", "a | D32x8.", "", "nur B\xC3\xBCndel mit vier Bahnen"},
        {"", "a | D32.", "wenn Prozessor/Kann(/Avx2) { x | G32 = 1. }", "fragt nach dem Prozessor"},
        {"", "a | D32.", "x | N32x4 = N32x4/Umgedeutet(D64x2/Alle(1)).", "nur B\xC3\xBCndel mit vier Bahnen"},
        {"", "a | [4]D32.", "x | D32x4 = D32x4/LadeTeil(ego/a; 1).", "'LadeTeil' gibt es f\xC3\xBCr B\xC3\xBCndel im Shader nicht"},
        {"", "a | [4]D32.", "D32x4/Alle(1)/Speichere(ego/a).", "unver\xC3\xA4nderlich"},
        {"", "a | [5]D32.", "x | D32x4 = D32x4/Lade(ego/a; 2).", "liegen nicht alle im Feld"},
        {"", "a | D32x4.", "ego/a[1] = 2.", "unver\xC3\xA4nderlich"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        char quelle[2048];
        snprintf(quelle, sizeof(quelle),
            "#import \"std/grafik/hlsl.sss\". #import \"std/grafik/einheit.sss\". "
            "#import \"std/mathe.sss\". #import \"std/kern.sss\". #import \"std/bündel.sss\".\n%s\n"
            "S || schablone { %s }\n"
            "impl Shader f\xC3\xBCr S\n{\n"
            "  Vertex || (*ego; ein | *Vertexeingabe) -> Vertexausgabe { aus | Vertexausgabe = {}. ergo aus. }\n"
            "  Fragment || (*ego; ein | *Fragmenteingabe) -> Option[Vek4] { %s ergo /Nichts. }\n"
            "}\n"
            "Ausf\xC3\xBChren || () -> G32 { w | S = {}. s | *dyn Shader = &w. ergo 0. }\n",
            fälle[i].vorher, fälle[i].feld, fälle[i].rumpf);
        BIS_text_t text = {.daten = quelle, .größe = (g32)strlen(quelle)};
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_hlsl.sss"), text), "Programm schreiben");
        const char* args[] = {sss_exe, "e/qs_hlsl.sss"};
        char ausgabe[4096] = {0};
        g32 code = -1;
        TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 2, &code, ausgabe, (g64)sizeof(ausgabe), NULL), "sss ausführen");
        if (code == 0 || strstr(ausgabe, fälle[i].meldung) == NULL)
        {
            fprintf(stderr, "\n%s\n%s\n", quelle, ausgabe);
        }
        TEST_ANNAHME(code != 0, "Das Programm darf nicht laufen");
        TEST_ANNAHME(strstr(ausgabe, fälle[i].meldung) != NULL, "Diagnose des Übersetzers fehlt");
    }
    bis_bs_datei_löschen(&bs, bis_text("e/qs_hlsl.sss"));
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

#include "d3d12_layout.inc"

static void
stdlib_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Stdlib_Prüfer* prüfer,
    BIS_text_t name,
    Stdlib_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

static void
stdlib_prüfer_mit_anspruch_ausführen(
    SPF_schöpfer_t* schöpfer,
    Stdlib_Prüfer* prüfer,
    BIS_text_t name,
    Stdlib_Prüfung* prüfung,
    FILE* ausgabe,
    int anspruch)
{
    qs_auswahl.anspruch = anspruch;
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, name, prüfung, ausgabe);
    qs_auswahl.anspruch = QS_ANSPRUCH_NORMAL;
}

Stdlib_Prüfer
stdlib_prüfer(void)
{
    Stdlib_Prüfer erg = {0};
    return erg;
}

void
stdlib_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer, FILE* ausgabe)
{
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Text als Laufzeitwert in VM und nativ"), stdlib_prüfer_text_werte_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/sammlung: Liste, Tabelle, Menge, Ring, Algorithmen"), stdlib_prüfer_sammlungen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/text: Textwirt, Suchen, Teilen, Zahlen lesen"), stdlib_prüfer_text_modul_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bidi: Gemischte Schreibrichtungen und arabische Buchstabenformen"), stdlib_prüfer_bidi_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/akzente: Zerlegte Akzente zusammensetzen, auch in Wieland"), stdlib_prüfer_akzente_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/diff & std/syntax: Eigenständige Module (Myers-Diff, Syntax-Tokenizer)"), stdlib_prüfer_diff_syntax_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/faser: Fasern in VM und nativ"), stdlib_prüfer_fasern_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/ea, std/datei: mehrere Fäden, Schließen beim Lesen"), stdlib_prüfer_ausgabe_fäden_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/datei, pfad, zeit, system und Standardfehler"), stdlib_prüfer_system_modul_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Programmargumente in der VM"), stdlib_prüfer_argumente_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Panik und Speichermangel in jedem Modus"), stdlib_prüfer_abbruch_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("»ergo F().« reicht alle Werte weiter"), stdlib_prüfer_ergo_weiterreichen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("»final« ändert den Rückgabewert nicht mehr"), stdlib_prüfer_final_rückgabe_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Parameter mit mehreren Namen, feste Bool-Werte"), stdlib_prüfer_parameter_namen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generische Signaturen mit dem eigenen Typ"), stdlib_prüfer_generik_signatur_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generische Methoden: impl, Vertrag, Vorgabe, Module, Einbettung"), stdlib_prüfer_generische_methoden_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Methoden direkt an Literalen"), stdlib_prüfer_methoden_an_literalen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Oberverträge hinter *dyn"), stdlib_prüfer_dyn_obervertrag_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Gelieferte Verbunde überleben die Routine"), stdlib_prüfer_gelieferte_verbunde_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ergebnisse eines Aufrufs vor einer Schleife"), stdlib_prüfer_ergebnisse_vor_schleife_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/netz: Adressen, TCP, UDP"), stdlib_prüfer_netz_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/netz: Fristen, Schließen, mehrere Fäden"), stdlib_prüfer_netz_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: Adressen, strenges Lesen, Weiterleitungen, gzip"), stdlib_prüfer_http_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: Fristen, Abbrechen, mehrere Fäden"), stdlib_prüfer_http_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: https"), stdlib_prüfer_https_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: https im Auftragnehmer"), stdlib_prüfer_https_auftragnehmer_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/hpack: Beispiele des RFC, Grenzen, hin und zurück"), stdlib_prüfer_hpack_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: HTTP/2, Rahmen für Rahmen, Verstöße, Fenster, Wiederholen"), stdlib_prüfer_http2_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: HTTP/2, Fristen, Abbrechen, mehrere Fäden"), stdlib_prüfer_http2_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: HTTP/2 im Auftragnehmer, Rahmen für Rahmen, Verstöße, Fenster"), stdlib_prüfer_http2_auftragnehmer_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: HTTP/2 im Auftragnehmer, Aufträge zugleich, Fristen, Beenden"), stdlib_prüfer_http2_auftragnehmer_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/tls: Zertifikate, Daten, kaputte Gegenseiten"), stdlib_prüfer_tls_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/tls: Fristen, Schließen, mehrere Fäden"), stdlib_prüfer_tls_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: Auftragnehmer, strenges Lesen, Antworten, Grenzen"), stdlib_prüfer_http_auftragnehmer_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/http: Auftragnehmer, Zeiten, Schließen, mehrere Fäden"), stdlib_prüfer_http_auftragnehmer_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/websocket: beide Seiten, Handschlag, kaputte Rahmen"), stdlib_prüfer_websocket_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/websocket: miteinander, Stille, Beenden, mehrere Fäden"), stdlib_prüfer_websocket_warten_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("In Fasern: std/netz"), stdlib_prüfer_fasern_netz_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("In Fasern: std/tls"), stdlib_prüfer_fasern_tls_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("In Fasern: std/http, beide Seiten"), stdlib_prüfer_fasern_http_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("In Fasern: std/http mit https"), stdlib_prüfer_fasern_https_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("In Fasern: std/http mit HTTP/2"), stdlib_prüfer_fasern_http2_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("In Fasern: std/websocket"), stdlib_prüfer_fasern_websocket_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generische Methoden: Aufruf über eine Schranke bei gleichen Namen"), stdlib_prüfer_schranken_methoden_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Überladung: generische Routinen, mehrere impl, mehrere Module"), stdlib_prüfer_überladung_module_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#prägen: Werte, Typen, Module, Überladung, Ausdrücke"), stdlib_prüfer_prägen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#anpassen: Typen, Werte, Überladung, Module, Methoden, #prägen"), stdlib_prüfer_anpassen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Lambdas: Module, Generik, Überladung, Schleifen, #!"), stdlib_prüfer_lambdas_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Closures: Verträge, Module, Generik, Überladung, Rahmen"), stdlib_prüfer_closures_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Endlose und tief verschachtelte Generik"), stdlib_prüfer_generik_grenzen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Module: Anweisungen auf Dateiebene (sss-aaxh)"), stdlib_prüfer_modulanweisungen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Globale Variablen nach Abhängigkeit (sss-0npp)"), stdlib_prüfer_globale_reihenfolge_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Feldmuster auf Sichten (sss-l40a)"), stdlib_prüfer_muster_sicht_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("impl-Rümpfe in tiefer Verschachtelung"), stdlib_prüfer_generik_impl_tiefe_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Lange Operatorketten (sss-da9)"), stdlib_prüfer_lange_ausdrücke_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/fenster"), stdlib_prüfer_fenster_prüfen, ausgabe, QS_ANSPRUCH_BILDSCHIRM);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/mathe: Skalare, Vektoren, Matrizen, Quaternionen"), stdlib_prüfer_mathe_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bit: Schieben von Zahlen, Konstanten und Bündeln"), stdlib_prüfer_bit_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/zufall: xoshiro256++, Bereiche, Mischen"), stdlib_prüfer_zufall_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/datum: Vergleichen, Rechnen, Vergangen, Unixzeit, Ausgabe"), stdlib_prüfer_datum_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/datei, std/zeit: Laufwerke und Ortszeit"), stdlib_prüfer_datei_laufwerke_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/zeitplan: Lesen, nächste Läufe, Beschreibung"), stdlib_prüfer_zeitplan_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/json: Lesen, Schreiben, Fehler, Speicher"), stdlib_prüfer_json_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Modulparameter: Ausprägungen, #wenn, Verträge, JSON_TIEFE"), stdlib_prüfer_modulparameter_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Module: #lokal in Rümpfen, Generik, Parametern (sss-by8.4)"), stdlib_prüfer_lokal_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Standardbibliothek: jedes Modul einzeln importieren, #lade nur für Teile (sss-by8.8)"), stdlib_prüfer_module_einzeln_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Modulparameter: Typen, Schranken, Weiterreichen"), stdlib_prüfer_modultypen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Modulparameter: Methoden übergebener Typen in Konstanten und #wenn"), stdlib_prüfer_modulmethoden_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generik: #wenn und #annahme rufen Methoden des Typparameters"), stdlib_prüfer_wenn_methoden_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generik: #anpassen ruft Methoden des Typparameters"), stdlib_prüfer_anpassen_methoden_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Speicherwirt: Schranke über Modulgrenzen"), stdlib_prüfer_speicherwirt_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/prüf: Prüfhelfer"), stdlib_prüfer_pruef_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik/bild: Pixel, BMP, PPM"), stdlib_prüfer_bild_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/idna: Rechnernamen mit Umlauten (UTS #46) und Punycode"), stdlib_prüfer_idna_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/ea: PufferLeser liest am Stück (sss-lunq)"), stdlib_prüfer_pufferleser_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/ea: PufferSchreiber, Schreiber und Leser kopieren am Stück (sss-zhh2)"), stdlib_prüfer_ea_am_stück_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/zlib: Packen, Entpacken, Prüfsummen, kaputte Daten"), stdlib_prüfer_zlib_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/zlib: Entpackleser, gzip, stockende und kaputte Quellen"), stdlib_prüfer_entpackleser_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik/bilddatei: PNG und JPEG, auch abgeschnitten und verfälscht"), stdlib_prüfer_bilddateien_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/schreibtisch: Dateidialoge und unbedenkliche Adressen"), stdlib_prüfer_schreibtisch_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik: Grafikeinheit und Softwarerasterer"), stdlib_prüfer_grafik_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik/zeichner2d: Formen, Schrift, Sprites"), stdlib_prüfer_zeichner2d_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/grafik/schrift: TTF, OTF, Rasterung und Schriftatlas"), stdlib_prüfer_schrift_prüfen, ausgabe, QS_ANSPRUCH_MITTEL);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/speicher: Flexarenawirt (Blöcke, Zurücksetzen, Basiswirt)"), stdlib_prüfer_flexarena_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kern, Zustand, Eingabe, Anordnung und Palette"), stdlib_prüfer_wieland_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Zeichenliste, SDF-Shader (Software und D3D12), Text und Symbole"), stdlib_prüfer_wieland_zeichnen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Teilknopf, Gruppen, Statusknopf, Wischzeile, Schnellwahl, Benutzermenü"), stdlib_prüfer_wieland_aktionen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Bereichsregler, Walzenwähler, Zifferblatt, Ziehfeld, Unterschrift, Umordnungsliste"), stdlib_prüfer_wieland_feineingaben_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Schwebekarte, Rückfrage, Kürztext, Klappkarte, Schleier, Inhaltsverzeichnis"), stdlib_prüfer_wieland_aufklappen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Lader, Fortschritt, Banner, Countdown, Kennzahl, Bewegung"), stdlib_prüfer_wieland_rückmeldung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Karussell, Kartenstapel, Bildvergleich, Bildbetrachter, Zuschnitt, Dock"), stdlib_prüfer_wieland_medien_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Inspektor und Verlaufseditor"), stdlib_prüfer_wieland_inspektor_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Pinnwand mit Karten und Verbindungen"), stdlib_prüfer_wieland_pinnwand_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Richtext lesen, ändern und als HTML schreiben"), stdlib_prüfer_wieland_richtext_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Richtext-Editor (Tastatur, Maus, Zwischenablage, Verweise, HTML-Ansicht)"), stdlib_prüfer_wieland_richtexteditor_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Pegelanzeige und offen stehende Kalender"), stdlib_prüfer_wieland_pegel_kalender_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kachelzeichner (Bild wie der Shader, geänderte Kacheln, Speicher)"), stdlib_prüfer_wieland_kacheln_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: neben #import derselben Bibliotheksdateien (sss-zpmf)"), stdlib_prüfer_lade_und_import_prüfen, ausgabe, QS_ANSPRUCH_GROẞ | QS_ANSPRUCH_MITTEL);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Basis-Komponenten, Steuerelemente, Textfeld und Überlagerungen"), stdlib_prüfer_wieland_komponenten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Segmentauswahl mit Hervorhebung und Symbolen"), stdlib_prüfer_wieland_segmente_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Erweiterte Eingaben (Textbereich, Zahlen- und Währungsfeld, Schlagwörter, Einmalcode, Kombifeld, Mehrfachauswahl)"), stdlib_prüfer_wieland_eingaben_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kalenderrechnung, Datums- und Zeitraumwähler"), stdlib_prüfer_wieland_datum_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Monate und Jahre im Kalender der Wähler"), stdlib_prüfer_wieland_kalenderebenen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Zeit-, Farb- und Emoji-Wähler"), stdlib_prüfer_wieland_farbe_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Drehregler, Fader, Kanalzug und Bewertung"), stdlib_prüfer_wieland_regler_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Fertige Zeiträume und 12-Stunden-Anzeige"), stdlib_prüfer_wieland_waehler_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Emoji-Wähler mit Hauttönen und zuletzt benutzten Emojis"), stdlib_prüfer_wieland_emoji_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Sperrbereich, Auslösung, auslaufende Ränder und Ziffern"), stdlib_prüfer_wieland_sperren_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kürzelrekorder und Ablagefläche"), stdlib_prüfer_wieland_kuerzel_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Menüknopf, Kontextmenü und Menüleiste"), stdlib_prüfer_wieland_menue_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Untermenüs und Kurzbuchstaben"), stdlib_prüfer_wieland_menue_unter_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Tastenkürzel in Menüs und Leisten"), stdlib_prüfer_wieland_menue_kuerzel_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Zugangsbaum"), stdlib_prüfer_wieland_zugang_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Bedienen über den Zugangsbaum"), stdlib_prüfer_wieland_zugang_wuensche_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Bildschirmleser"), stdlib_prüfer_wieland_bildschirmleser_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Eingabemethoden"), stdlib_prüfer_wieland_eingabemethode_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Befehlspalette (unscharfe Suche, Tastatur, Fokus)"), stdlib_prüfer_wieland_palette_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Seitenleiste, Brotkrumen, Werkzeug- und Statusleiste, Dokumentregister"), stdlib_prüfer_wieland_navigation_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Aufklappfenster und Schublade"), stdlib_prüfer_wieland_einblendung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Klappbereich, Akkordeon, Skelett und Tour"), stdlib_prüfer_wieland_tour_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: App-Schale (Fenster, Grafik, Größe, Schlafen, Eingaben, Erscheinungsbild, Lecks)"), stdlib_prüfer_wieland_anwendung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ | QS_ANSPRUCH_BILDSCHIRM);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: eigene Titelleiste (Fensterknöpfe, Anfassen, App-Schale)"), stdlib_prüfer_wieland_titelleiste_prüfen, ausgabe, QS_ANSPRUCH_GROẞ | QS_ANSPRUCH_BILDSCHIRM);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: App-Schale mit Textfeld (Tippen, Zeigerform, Zwischenablage des Systems)"), stdlib_prüfer_wieland_anwendung_text_prüfen, ausgabe, QS_ANSPRUCH_GROẞ | QS_ANSPRUCH_BILDSCHIRM);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Schriften des Systems für fehlende Zeichen"), stdlib_prüfer_wieland_systemschriften_prüfen, ausgabe, QS_ANSPRUCH_GROẞ | QS_ANSPRUCH_BILDSCHIRM);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild aller Komponenten"), stdlib_prüfer_wieland_lecks_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild der Menüs, Leisten und Einblendungen"), stdlib_prüfer_wieland_lecks_navigation_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Virtuelle Liste und Tabelle"), stdlib_prüfer_wieland_daten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Datenraster"), stdlib_prüfer_wieland_raster_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Baum, Baumtabelle und Filterleiste"), stdlib_prüfer_wieland_baum_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Seitliches Blättern in Kern, Tabelle und Datenraster"), stdlib_prüfer_wieland_quer_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Baumtabelle mit Ziehen, Kontextmenü und Tippsuche"), stdlib_prüfer_wieland_baum_ziehen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Pfadleiste, Dateidialog und Namenshilfen"), stdlib_prüfer_wieland_dateien_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Dateierkunder"), stdlib_prüfer_wieland_dateierkunder_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild der Datenkomponenten"), stdlib_prüfer_wieland_lecks_daten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Docking-Arbeitsbereich und Layout-Serialisierung"), stdlib_prüfer_wieland_docking_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kanban-Tafel, Wochen- und Monatskalender, Gantt-Diagramm"), stdlib_prüfer_wieland_planung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kurven-Editor und Zeitleisten-Editor"), stdlib_prüfer_wieland_kurve_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Knoten-Editor"), stdlib_prüfer_wieland_knoten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild der Docking- und Planungskomponenten"), stdlib_prüfer_wieland_lecks_planung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Codeblock, JSON-Ansicht und Code-Editor"), stdlib_prüfer_wieland_code_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Diff-Ansicht und Markdown-Ansicht"), stdlib_prüfer_wieland_diff_md_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Terminal-Ansicht, Log-Konsole und Hex-Ansicht"), stdlib_prüfer_wieland_konsole_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild der Code- und Text-Werkzeuge"), stdlib_prüfer_wieland_lecks_code_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Linien-, Balken- und Ringdiagramm, Messanzeige und Anmerkungen"), stdlib_prüfer_wieland_diagramme_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Wärme- und Baumkarte, Netz, Trichter, Sankey, Streu und Kerzen"), stdlib_prüfer_wieland_schaubilder_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Punktmatrix, Ereignisspur, Messwertanzeige und Punktschrift"), stdlib_prüfer_wieland_instrumente_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Diagramme mit der Tastatur"), stdlib_prüfer_wieland_diagramm_tasten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Waffel, Teilungs- und Belegungsbalken, Balkenliste, Ringe und Kalenderwärmekarte"), stdlib_prüfer_wieland_verteilungen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild der Diagramme und Instrumente"), stdlib_prüfer_wieland_lecks_diagramme_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Abzeichen an Knöpfen, Feldern, Reitern, Auswahl, Menüs und Leisten"), stdlib_prüfer_wieland_abzeichen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Oberfläche und Text von rechts nach links"), stdlib_prüfer_wieland_richtung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Escape und Fokus bei offenen Schichten"), stdlib_prüfer_wieland_bedienung_schichten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Lange Listen und hohe Dialoge passen ins Fenster"), stdlib_prüfer_wieland_bedienung_höhe_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Reihenfolge der Eingaben, AltGr, Rückgängig, doppelte Kennungen"), stdlib_prüfer_wieland_bedienung_tasten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kontraste aller Paletten nach WCAG 2.2"), stdlib_prüfer_wieland_bedienung_kontrast_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Fokusring, Klickziele und Zeichenfehler"), stdlib_prüfer_wieland_bedienung_ring_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Finger und Stift tippen, blättern, halten und ziehen"), stdlib_prüfer_wieland_berührung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Blättern mit Tastatur, Rad und Bahn, der Fokus bleibt in der Sicht"), stdlib_prüfer_wieland_bedienung_blättern_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Fokusgruppen, Register, Auswahlliste, Kurzinfo, Griffe, Namen"), stdlib_prüfer_wieland_bedienung_tastatur_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Die Eingabetaste löst den Hauptknopf der Schicht aus"), stdlib_prüfer_wieland_bedienung_hauptknopf_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Formularfeld mit allen Arten von Eingaben"), stdlib_prüfer_wieland_bedienung_formular_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Optionen von Knopf, Kästchen, Regler, Hinweis und Feldern"), stdlib_prüfer_wieland_grundteile_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Optionen von Dialog, Meldung und Mehrfachauswahl"), stdlib_prüfer_wieland_grundebenen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Meldungen mit Aktion und ihre Dauer"), stdlib_prüfer_wieland_bedienung_meldungen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Bedienung nach den Werten des Systems"), stdlib_prüfer_wieland_bedienung_system_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Hausfarbe, Dichte, Schriftfaktor und eigene Token"), stdlib_prüfer_wieland_bedienung_vorgabe_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Sprachtafel mit Deutsch und Englisch"), stdlib_prüfer_wieland_bedienung_sprache_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Das Mausrad hat genau einen Empfänger"), stdlib_prüfer_wieland_mausrad_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Fehlerbehebungen aus CUI-PRs (Ecken, Falten, Tipp, Scroll-Bindung, Komponenten)"), stdlib_prüfer_wieland_cui_fehler_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Rad an Reglern mit Schritt, Zeilenende in langen Wörtern, Menü ohne Zeiger, Kurzinfo, Chips"), stdlib_prüfer_wieland_cui_bedienung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Kürzel an Reglern, Befehlspalette über Offenem, Rechtsklick auf Inneres"), stdlib_prüfer_wieland_cui_tasten_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Mehrere Dateien wählen, Sortierung aufheben"), stdlib_prüfer_wieland_cui_dateien_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Menü oder Dialog offen, Hexwert im Farbwähler, Termine ziehen"), stdlib_prüfer_wieland_cui_abfragen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Texte auf einer Grundlinie, Abstand der Einzelbilder"), stdlib_prüfer_wieland_cui_anordnung_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Der Textvorrat ändert kein Ergebnis"), stdlib_prüfer_wieland_textvorrat_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/regex: Muster, Gruppen, Fehler, Schrittgrenze"), stdlib_prüfer_regex_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Spuransicht, Flammendiagramm, Netzwerk-Wasserfall"), stdlib_prüfer_wieland_spuren_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Leinwand, Reinblendsteuerung, Formatleiste, Direkt-Zeiger"), stdlib_prüfer_wieland_leinwand_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Commitgraph, Abhängigkeitsgraph, Bauablauf"), stdlib_prüfer_wieland_graphen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Prüfübersicht, Regexprüfer, Abfragebauer"), stdlib_prüfer_wieland_prüfwerkzeuge_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Verlaufs- und Stufenregler, Palette, Seitenverhältnis, Saat"), stdlib_prüfer_wieland_kreativ_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Sprache, Gespräch, Assistent, Eingabezeile"), stdlib_prüfer_wieland_gespräch_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks und stationäres Einzelbild der Ausbaustufe 8"), stdlib_prüfer_wieland_lecks_gespräch_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Problemliste, Stapelspur, Abdeckung, Herkunft"), stdlib_prüfer_wieland_befunde_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Schlüsselwerte, Anfrageleiste, Schnittstellen, Funktionsschalter"), stdlib_prüfer_wieland_anfragen_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("d/rest/anfragedatei: .http-Dateien lesen, ändern, vorbereiten"), stdlib_prüfer_anfragedatei_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("d/rest/oberfläche: Anfragen bedienen und senden"), stdlib_prüfer_wieland_rest_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Zeitplanwähler, Tastenbelegung, Verfügbarkeit, Zeithistogramm"), stdlib_prüfer_wieland_betrieb_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bündel: jede Rechnung jeder Bahnart gegen einzelne Zahlen"), stdlib_prüfer_bündel_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bündel: 32 Byte wie zweimal 16, nativ mit AVX2"), stdlib_prüfer_bündel_breit_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bündel: Text, Bilder, Mischen und Mat4 wie mit einzelnen Zahlen"), stdlib_prüfer_bündel_nutzung_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/bündel: Shader auf Softwareeinheit und D3D12 (WARP)"), stdlib_prüfer_bündel_shader_prüfen, ausgabe, QS_ANSPRUCH_MITTEL | QS_ANSPRUCH_BILDSCHIRM);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bündel: JIT wie interpretiert, mit und ohne SSE4.2"), stdlib_prüfer_bündel_jit_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/bündel: Fallen im JIT"), stdlib_prüfer_bündel_jit_fallen_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Assistent, Ergebniskarte, Auswahlleiste, Verhältnisregler"), stdlib_prüfer_wieland_assistent_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks von Befunden, Schnittstellen und Assistent"), stdlib_prüfer_wieland_lecks_befunde_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Speicherlecks von Zeitplan, Tasten, Verfügbarkeit und Histogramm"), stdlib_prüfer_wieland_lecks_betrieb_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Jedes Modul einzeln laden (Teil 1 von 4)"), stdlib_prüfer_wieland_module_einzeln_0_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Jedes Modul einzeln laden (Teil 2 von 4)"), stdlib_prüfer_wieland_module_einzeln_1_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Jedes Modul einzeln laden (Teil 3 von 4)"), stdlib_prüfer_wieland_module_einzeln_2_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/wieland: Jedes Modul einzeln laden (Teil 4 von 4)"), stdlib_prüfer_wieland_module_einzeln_3_prüfen, ausgabe, QS_ANSPRUCH_GROẞ);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik/hlsl: Shader nach HLSL, von D3DCompile angenommen"), stdlib_prüfer_hlsl_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik/hlsl: Diagnosen für nicht Übersetzbares"), stdlib_prüfer_hlsl_diagnosen_prüfen, ausgabe);
    stdlib_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("std/grafik/d3d12: COM-Tabellen und Strukturen wie im Windows-SDK"), stdlib_prüfer_d3d12_layout_prüfen, ausgabe);
    stdlib_prüfer_mit_anspruch_ausführen(schöpfer, prüfer, bis_text("std/grafik/d3d12: dieselben Bilder wie die Softwareeinheit (WARP, Prüfschicht)"), stdlib_prüfer_d3d12_prüfen, ausgabe, QS_ANSPRUCH_MITTEL | QS_ANSPRUCH_BILDSCHIRM);
}
