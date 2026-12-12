#include "bis/feld.h"
#include "bis/speicher.c"
#include "bis/feld.c"
#include "bis/segment_feld.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/kette.c"
#include "bis/text.c"
#include "bis/tabelle.c"
#include "bis/intern.c"
#include "bis/wert.c"
#include "bis/bs.c"
#include "bis/pool.c"
#include "bis/json.c"
#include "dst/kmd.c"
#include "spf/schöpfer.c"
#include "spf/modul.c"
#include "spf/ereignis.c"
#include "spf/quelle.c"
#include "spf/spanne.c"
#include "spf/fehler.c"
#include "spf/diagnostik.c"
#include "spf/zone.c"
#include "spf/symbol.c"
#include "spf/datentyp.c"
#include "spf/zeichen.c"
#include "spf/glied.c"
#include "spf/lexer.c"
#include "spf/asb.c"
#include "spf/syntax.c"
#include "spf/semantik.c"
#include "spf/ir.c"
#include "spf/opt.c"
#include "spf/senker.c"
#include "spf/vm.c"
#include "spf/x64_kodierer.c"
#include "spf/vm_fremd.c"
#include "spf/x64_regalloc.c"
#include "spf/x64_objekt.c"
#include "spf/x64.c"
#include "spf/comptime.c"
#include "spf/bedingt.c"
#include "spf/parallel.c"
#include "spf/verzeichnis.c"
#include "spf/lsp.c"
#include "spf/syntaxdatei.c"
#include "spf/c_dekl.c"
#include "spf/repl.c"
#include "spf/version.h"

static void
sss_hilfe_ausgeben(void)
{
    fprintf(stdout,
        "SSS Ersteller & Bytecode-VM\n"
        "Verwendung:\n"
        "  sss.exe [Optionen] <datei.sss> [weitere_dateien.sss ...]\n"
        "  sss.exe -r | --repl\n"
        "  sss.exe -v | --version\n"
        "  sss.exe --lsp\n"
        "  sss.exe --syntax <Ziel> [-o <Pfad>]\n\n"
        "Optionen:\n"
        "  -r, --repl            Interaktive REPL-Sitzung auf der Bytecode-VM starten\n"
        "      --lsp             Language-Server (JSON-RPC über stdio) starten\n"
        "      --syntax <Ziel>   Syntaxdatei ausgeben: vim (auch nvim), json; mit -o in eine Datei\n"
        "      --threads <N>     Anzahl Arbeiter-Fäden für parallele Pipeline (Standard: 1, 0 = automatisch)\n"
        "  -s, --start <Name>    Startroutine wählen (Standard: Ausführen)\n"
        "      --backend <Name>  Backend wählen: vm (Standard), x64 (nativer x86-64-AOT-Ersteller)\n"
        "  -o, --ausgabe <Pfad>  Ausgabedatei für --backend x64 (erforderlich)\n"
        "  -c, --nur-objekt      Bei --backend x64 nur relokierbare Objektdatei (.obj/.o) erzeugen\n"
        "      --bib             Bei --backend x64 eine gemeinsame C-Bibliothek (.dll + .lib / .so) erzeugen\n"
        "      --dekl <Pfad.h>   C-Header mit Prototypen und Strukturen für alle #export-Routinen schreiben\n"
        "      --ziel <Ziel>     Zielplattform: windows (win64) oder linux (sysv) (Standard: Host)\n"
        "      --modus <Modus>   Sicherheitsprofil: debug (Standard), sicher, schnell, klein\n"
        "      --opt <Stufe>     IR-Optimierung: 0, 1, 2, s (Standard: abgeleitet aus --modus)\n"
        "      --ir              Typisierte SSA-IR ausgeben\n"
        "      --asb             Abstrakten Syntaxbaum (ASB) ausgeben\n"
        "      --check           Nur prüfen (Lexer, Parser, Semantik, Comptime, IR-Verifier)\n"
        "      --ohne-fremd      Nie fremden Code ausführen (»--check« tut das ohnehin nicht)\n"
        "      --ohne-sw         Keine Selbstwahrnehmung zur Laufzeit (»Selbst/Info« nur noch in »#!«)\n"
        "      --ereignisse      Pipeline-Ereignisse mit Zeitstempel protokollieren\n"
        "      --zeit            Ausführungszeit in Millisekunden ausgeben\n"
        "  -v, --version         Version anzeigen\n"
        "  -h, --hilfe           Diese Hilfe anzeigen\n");
}

static void
sss_diagnosen_ausgeben(SPF_diagnostik_t* diag, FILE* ausgabe)
{
    if (diag == NULL)
    {
        return;
    }

    spf_diagnostik_sortieren(diag);
    g32 anz = bis_feld_anzahl(diag->meldungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        spf_diagnostik_meldung_ausgeben(*m, ausgabe);
    }
}

// Nach `#!`: die Warnungen der Semantik sind bereits ausgegeben
static void
sss_diagnosen_ohne_warnungen_ausgeben(SPF_diagnostik_t* diag, FILE* ausgabe)
{
    spf_diagnostik_sortieren(diag);
    for (g32 i = 0; i < bis_feld_anzahl(diag->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        if (m->fehler == NULL || m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_WARNUNG)
        {
            spf_diagnostik_meldung_ausgeben(*m, ausgabe);
        }
    }
}

static int
sss_syntaxdatei_erzeugen(BIS_betriebssystem_t* bs, DST_kmd_t* kmd)
{
    const char* ziel = dst_kmd_wert(kmd, "syntax");
    w32 ist_vim = (strcmp(ziel, "vim") == 0 || strcmp(ziel, "nvim") == 0);
    w32 ist_json = (strcmp(ziel, "json") == 0);
    if (!ist_vim && !ist_json)
    {
        fprintf(stderr, "Fehler: Unbekanntes Syntax-Ziel '%s' (erlaubt: vim, nvim, json).\n", ziel);
        return 1;
    }

    char* pfad = dst_kmd_gesetzt(kmd, "o") ? dst_kmd_wert(kmd, "o") : dst_kmd_wert(kmd, "ausgabe");

    BIS_json_schreiber_t puffer;
    bis_json_schreiber_init(&puffer, *bs);
    if (ist_json)
    {
        spf_syntaxdatei_json(&puffer);
    }
    else
    {
        spf_syntaxdatei_vim(&puffer);
    }
    BIS_text_t inhalt = bis_json_schreiber_text(&puffer);

    int rückgabe_code = 0;
    if (pfad != NULL && pfad[0] != '\0')
    {
        if (!bis_bs_datei_schreiben(bs, bis_text(pfad), inhalt))
        {
            fprintf(stderr, "Fehler: Syntaxdatei '%s' konnte nicht geschrieben werden.\n", pfad);
            rückgabe_code = 1;
        }
    }
    else if (fwrite(inhalt.daten, 1, (size_t)inhalt.größe, stdout) != (size_t)inhalt.größe)
    {
        rückgabe_code = 1;
    }

    bis_json_schreiber_zerstören(&puffer);
    return rückgabe_code;
}

static const char*
sss_ereignis_art_name(n32 art)
{
    switch (art)
    {
        case SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN:      return "LEX_BEGONNEN";
        case SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET:       return "LEX_BEENDET";
        case SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN:   return "SYNTAX_BEGONNEN";
        case SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET:    return "SYNTAX_BEENDET";
        case SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN: return "SEMANTIK_BEGONNEN";
        case SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET:  return "SEMANTIK_BEENDET";
        case SPF_EREIGNIS_ART_COMPTIME_BEGONNEN:         return "COMPTIME_BEGONNEN";
        case SPF_EREIGNIS_ART_COMPTIME_BEENDET:          return "COMPTIME_BEENDET";
        case SPF_EREIGNIS_ART_IR_GENERIERUNG_BEGONNEN:   return "IR_BEGONNEN";
        case SPF_EREIGNIS_ART_IR_GENERIERUNG_BEENDET:    return "IR_BEENDET";
        case SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEGONNEN:   return "OPT_BEGONNEN";
        case SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEENDET:    return "OPT_BEENDET";
        case SPF_EREIGNIS_ART_AUSFÜHRUNG_BEGONNEN:       return "AUSFUEHRUNG_BEGONNEN";
        case SPF_EREIGNIS_ART_AUSFÜHRUNG_BEENDET:        return "AUSFUEHRUNG_BEENDET";
        case SPF_EREIGNIS_ART_DIAGNOSE_GEMELDET:         return "DIAGNOSE";
        case SPF_EREIGNIS_ART_QUELLTEXT_EINGESPEIST:     return "QUELLTEXT_EINGESPEIST";
        default:                                         return NULL;
    }
}

static SPF_ereignis_antwort_e
sss_cli_ereignis_protokoll(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SPF_ereignis_t* ereignis,
    void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    if (ereignis == NULL || kontext == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    const char* name = sss_ereignis_art_name(ereignis->art);
    if (name == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    n64 start_ns = *(const n64*)kontext;
    d64 delta_ms = bis_bs_zeit_differenz_ms(start_ns, ereignis->zeitstempel_ns);
    fprintf(stdout, "[Ereignis +%7.3f ms] %-20s (%.*s)\n",
        delta_ms,
        name,
        (int)ereignis->quelle.größe,
        ereignis->quelle.daten != NULL ? ereignis->quelle.daten : "");
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

int
main(int argc, char* argv[])
{
    bis_bs_argumente_utf8(&argc, &argv);

    BIS_betriebssystem_t bs = bis_bs();
    bis_bs_konsole_init(&bs);

    n64 start_ns = bis_bs_zeit_ns(&bs);

    BIS_speicher_t pspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    SPF_schöpfer_t schöpfer = spf_schöpfer(&pspeicher, &fspeicher, bs);

    DST_kmd_t kmd = {0};
    dst_kmd_marke(&kmd, "r");
    dst_kmd_marke(&kmd, "repl");
    dst_kmd_marke(&kmd, "lsp");
    dst_kmd_marke(&kmd, "ir");
    dst_kmd_marke(&kmd, "asb");
    dst_kmd_marke(&kmd, "check");
    dst_kmd_marke(&kmd, "ohne-fremd");
    dst_kmd_marke(&kmd, "ohne-sw");
    dst_kmd_marke(&kmd, "c");
    dst_kmd_marke(&kmd, "nur-objekt");
    dst_kmd_marke(&kmd, "bib");
    dst_kmd_marke(&kmd, "ereignisse");
    dst_kmd_marke(&kmd, "zeit");
    dst_kmd_marke(&kmd, "h");
    dst_kmd_marke(&kmd, "hilfe");
    dst_kmd_marke(&kmd, "v");
    dst_kmd_marke(&kmd, "version");
    dst_kmd_param(&kmd, "s", "Ausführen");
    dst_kmd_param(&kmd, "start", "Ausführen");
    dst_kmd_param(&kmd, "backend", "vm");
    dst_kmd_param(&kmd, "o", "");
    dst_kmd_param(&kmd, "ausgabe", "");
    dst_kmd_param(&kmd, "ziel", "");
    dst_kmd_param(&kmd, "modus", "debug");
    dst_kmd_param(&kmd, "opt", "");
    dst_kmd_param(&kmd, "threads", "1");
    dst_kmd_param(&kmd, "syntax", "");
    dst_kmd_param(&kmd, "dekl", "");

    dst_kmd_einlesen(&kmd, argc, argv);

    g32 fäden = 1;
    if (dst_kmd_gesetzt(&kmd, "threads"))
    {
        char* f_str = dst_kmd_wert(&kmd, "threads");
        if (f_str != NULL && f_str[0] != '\0')
        {
            fäden = (g32)strtol(f_str, NULL, 10);
            if (fäden < 0) fäden = 1;
        }
    }

    BIS_pool_t* pool = NULL;
    if (fäden != 1)
    {
        pool = bis_pool_erstellen(&pspeicher);
        bis_pool_init(&pspeicher, pool, fäden);
        spf_schöpfer_pool_setzen(&schöpfer, pool);
    }

    SPF_ereignis_empfänger_t cli_ev_emp = {
        .name = bis_text("cli_protokoll"),
        .EreignisVerarbeiten = sss_cli_ereignis_protokoll,
        .kontext = &start_ns,
    };
    if (dst_kmd_gesetzt(&kmd, "ereignisse"))
    {
        spf_ereignis_empfänger_abo(&pspeicher, &schöpfer, &cli_ev_emp);
    }

    if (dst_kmd_gesetzt(&kmd, "h") || dst_kmd_gesetzt(&kmd, "hilfe"))
    {
        sss_hilfe_ausgeben();
        bis_speicher_arena_zerstören(&fspeicher);
        bis_speicher_arena_zerstören(&pspeicher);
        return 0;
    }

    if (dst_kmd_gesetzt(&kmd, "v") || dst_kmd_gesetzt(&kmd, "version"))
    {
        fprintf(stdout, "sss %s\n", SPF_VERSION);
        bis_speicher_arena_zerstören(&fspeicher);
        bis_speicher_arena_zerstören(&pspeicher);
        return 0;
    }

    int rückgabe_code = 0;
    // Erlaubnis für fremden Code; bleibt bei »--check« und »--ohne-fremd« NULL
    SPF_fremd_t* fremd_erlaubnis = NULL;

    // Wie das Ziel muss auch das vor dem Einlesen feststehen (`#wenn SELBSTWAHRNEHMUNG`)
    schöpfer.ohne_sw = dst_kmd_gesetzt(&kmd, "ohne-sw");

    // Auch der Sicherheitsmodus (`#wenn SICHERHEITSMODUS`)
    if (dst_kmd_gesetzt(&kmd, "modus"))
    {
        char* modus_str = dst_kmd_wert(&kmd, "modus");
        if (modus_str != NULL)
        {
            if (strcmp(modus_str, "sicher") == 0 || strcmp(modus_str, "ReleaseSicher") == 0)
            {
                schöpfer.sicherheits_modus = SPF_SICHERHEIT_RELEASE_SICHER;
            }
            else if (strcmp(modus_str, "schnell") == 0 || strcmp(modus_str, "ReleaseSchnell") == 0)
            {
                schöpfer.sicherheits_modus = SPF_SICHERHEIT_RELEASE_SCHNELL;
            }
            else if (strcmp(modus_str, "klein") == 0 || strcmp(modus_str, "ReleaseKlein") == 0)
            {
                schöpfer.sicherheits_modus = SPF_SICHERHEIT_RELEASE_KLEIN;
            }
        }
    }

    // Die Zielplattform muss vor dem Einlesen feststehen (`#wenn`)
    if (dst_kmd_gesetzt(&kmd, "ziel"))
    {
        char* z_str = dst_kmd_wert(&kmd, "ziel");
        if (z_str != NULL && (strcmp(z_str, "linux") == 0 || strcmp(z_str, "sysv") == 0 ||
                              strcmp(z_str, "elf") == 0 || strcmp(z_str, "elf64") == 0))
        {
            schöpfer.ziel_sysv = true;
        }
        else if (z_str != NULL && (strcmp(z_str, "windows") == 0 || strcmp(z_str, "win64") == 0 ||
                                   strcmp(z_str, "coff") == 0))
        {
            schöpfer.ziel_sysv = false;
        }
        else if (z_str != NULL && z_str[0] != '\0')
        {
            fprintf(stderr, "Fehler: Unbekanntes Ziel '%s' (erlaubt: windows, linux, win64, sysv).\n", z_str);
            rückgabe_code = 1;
            goto aufräumen;
        }
    }

    if (dst_kmd_gesetzt(&kmd, "syntax"))
    {
        rückgabe_code = sss_syntaxdatei_erzeugen(&bs, &kmd);
        goto aufräumen;
    }

    if (dst_kmd_gesetzt(&kmd, "lsp"))
    {
        SPF_lsp_server_t* lsp = spf_lsp_server_erstellen(&pspeicher);
        spf_lsp_server_init(lsp, bs, fäden);
        rückgabe_code = spf_lsp_stdio_schleife(lsp, stdin, stdout);
        spf_lsp_server_zerstören(lsp);
        goto aufräumen;
    }

    if (dst_kmd_gesetzt(&kmd, "r") || dst_kmd_gesetzt(&kmd, "repl"))
    {
        SPF_repl_t* repl = spf_repl_erstellen(&pspeicher);
        spf_repl_init(&pspeicher, &fspeicher, bs, repl);
        if (!dst_kmd_gesetzt(&kmd, "ohne-fremd") && bis_bs_hat_fremden_code())
        {
            fremd_erlaubnis = spf_fremd_erstellen(&pspeicher);
            repl->fremd = fremd_erlaubnis;
            repl->ziel_sysv = schöpfer.ziel_sysv;
        }
        if (dst_kmd_gesetzt(&kmd, "ir"))
        {
            repl->zeige_ir = true;
        }

        fprintf(stdout, "SSS REPL (Bytecode-VM) - Tippe :hilfe fuer Befehle, :ende zum Beenden.\n");
        char zeile_puffer[4096];
        w32 fortsetzung = false;
        while (!repl->beenden)
        {
            fprintf(stdout, fortsetzung ? ".. " : ">> ");
            fflush(stdout);
            if (!bis_bs_konsole_zeile_lesen(&bs, zeile_puffer, (g64)sizeof(zeile_puffer), NULL))
            {
                break;
            }
            fortsetzung = spf_repl_zeile_ausführen(repl, bis_text(zeile_puffer), stdout, NULL).unvollständig;
        }
        if (!repl->beenden)
        {
            spf_repl_abschließen(repl, stdout, NULL);
        }
    }
    else
    {
        if (dst_kmd_freie_werte_anzahl(&kmd) == 0)
        {
            fprintf(stderr, "Fehler: es wurde keine Datei übergeben.\n");
            sss_hilfe_ausgeben();
            rückgabe_code = 1;
            goto aufräumen;
        }

        // Paralleles Multi-Datei-Prüfen (Stufe 1: pro Datei Lexen/Parsen), wenn mehrere Dateien übergeben wurden
        g32 freie_anzahl = dst_kmd_freie_werte_anzahl(&kmd);
        if (freie_anzahl > 1 && dst_kmd_gesetzt(&kmd, "check"))
        {
            SPF_datei_eingabe_t* eingaben = (SPF_datei_eingabe_t*)pspeicher.Anfordern(
                &pspeicher, (g64)freie_anzahl * (g64)sizeof(SPF_datei_eingabe_t));
            SPF_datei_ergebnis_t* ergebnisse = (SPF_datei_ergebnis_t*)pspeicher.Anfordern(
                &pspeicher, (g64)freie_anzahl * (g64)sizeof(SPF_datei_ergebnis_t));
            SPF_diagnostik_t* gesamt_diag = spf_diagnostik(&pspeicher);

            for (g32 i = 0; i < freie_anzahl; ++i)
            {
                eingaben[i].dateiname = bis_text(dst_kmd_freier_wert(&kmd, i));
                eingaben[i].inhalt = bis_text("");
                eingaben[i].hat_inhalt = false;
            }

            w32 alle_ok = spf_parallel_dateien_parsen(
                &pspeicher, &schöpfer, pool, eingaben, freie_anzahl, ergebnisse, gesamt_diag);
            if (!alle_ok || spf_diagnostik_hat_fehler(*gesamt_diag))
            {
                sss_diagnosen_ausgeben(gesamt_diag, stderr);
                spf_parallel_datei_ergebnisse_freigeben(ergebnisse, freie_anzahl);
                rückgabe_code = 1;
                goto aufräumen;
            }

            spf_parallel_datei_ergebnisse_freigeben(ergebnisse, freie_anzahl);
            fprintf(stdout, "Prüfung erfolgreich (%d Dateien, 0 Fehler).\n", freie_anzahl);
            goto aufräumen;
        }

        BIS_text_t dateiname = bis_text(dst_kmd_freier_wert(&kmd, 0));
        BIS_datei_t datei = {0};
        if (!bis_speicher_datei_einlesen(schöpfer.pspeicher, &schöpfer.bs, dateiname, &datei))
        {
            fprintf(stderr, "Fehler: Datei '%s' konnte nicht eingelesen werden.\n", dateiname.daten);
            rückgabe_code = 1;
            goto aufräumen;
        }

        SPF_diagnostik_t* gesamt_diag = spf_diagnostik(schöpfer.pspeicher);

        SPF_lexer_t* lexer = spf_lexer(schöpfer.pspeicher, dateiname, datei.inhalt);
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);
        spf_diagnostik_übernehmen(schöpfer.pspeicher, gesamt_diag, &lexer->diagnostik);

        SPF_syntax_t* syntax = spf_syntax(&schöpfer, dateiname, glieder);
        SYN_asb_t* asb = spf_syn_starten(syntax, 0);
        spf_diagnostik_übernehmen(schöpfer.pspeicher, gesamt_diag, &syntax->diagnostik);

        if (dst_kmd_gesetzt(&kmd, "asb"))
        {
            fprintf(stdout, "Ausgabe des ASB:\n\n");
            syn_asb_ausgeben(schöpfer.fspeicher, asb, stdout);
            schöpfer.fspeicher->Zurücksetzen(schöpfer.fspeicher);
        }

        if (spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        SEM_zone_t* system = spf_sem_zone(schöpfer.pspeicher, bis_text("system"), NULL);
        SEM_zone_t* global = spf_sem_zone(schöpfer.pspeicher, bis_text("global"), system);
        sem_system_zone_init(schöpfer.pspeicher, system);

        SEM_t* semantik = sem_neu(schöpfer.pspeicher, asb, system, global);
        char* dekl_pfad = dst_kmd_gesetzt(&kmd, "dekl") ? dst_kmd_wert(&kmd, "dekl") : "";
        w32 hat_dekl = dst_kmd_gesetzt(&kmd, "dekl");
        if (hat_dekl && (dekl_pfad == NULL || dekl_pfad[0] == '\0'))
        {
            fprintf(stderr, "Fehler: --dekl erfordert einen Dateipfad (z. B. --dekl bibliothek.h).\n");
            rückgabe_code = 1;
            goto aufräumen;
        }

        w32 braucht_haupt = !dst_kmd_gesetzt(&kmd, "bib") && !dst_kmd_gesetzt(&kmd, "c") && !dst_kmd_gesetzt(&kmd, "nur-objekt") && !hat_dekl;
        sem_starten(&schöpfer, semantik, braucht_haupt);
        spf_diagnostik_übernehmen(schöpfer.pspeicher, gesamt_diag, semantik->diagnostik);

        if (spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }
        // nur Warnungen: ausgeben und weitermachen
        if (spf_diagnostik_hat_meldungen(*gesamt_diag))
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
        }

        // Compile-Time Execution (#!)
        if (!dst_kmd_gesetzt(&kmd, "check") && !dst_kmd_gesetzt(&kmd, "ohne-fremd") && bis_bs_hat_fremden_code())
        {
            fremd_erlaubnis = spf_fremd_erstellen(schöpfer.pspeicher);
        }
        n64 übersprungen = 0;
        SPF_comptime_optionen_t ct_opt = {
            .max_schritte = SPF_COMPTIME_STANDARD_FUEL,
            .ausgabe = stdout,
            .ausgabe_puffer = NULL,
            .fremd = fremd_erlaubnis,
            .übersprungen = &übersprungen,
        };
        if (!spf_comptime_ausführen(schöpfer.pspeicher, &schöpfer, asb, semantik, ct_opt))
        {
            sss_diagnosen_ohne_warnungen_ausgeben(semantik->diagnostik, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        if (übersprungen > 0)
        {
            sss_diagnosen_ohne_warnungen_ausgeben(semantik->diagnostik, stderr);
            // Ohne den Wert würde der Ausdruck erst zur Laufzeit gerechnet
            if (!dst_kmd_gesetzt(&kmd, "check"))
            {
                fprintf(stderr, "Fehler: Zum Bauen oder Ausführen fehlt der Wert eines »#!«; %s.\n",
                    bis_bs_hat_fremden_code()
                        ? "ohne »--ohne-fremd« wird es ausgewertet"
                        : "fremde Aufrufe gibt es auf dieser Plattform (WebAssembly) nicht");
                rückgabe_code = 1;
                goto aufräumen;
            }
        }

        // AST -> typisierte SSA-IR
        SPF_senker_t* senker = spf_senker_erstellen(schöpfer.pspeicher);
        spf_senker_init(schöpfer.pspeicher, senker, &schöpfer, asb, semantik);
        senker->sicherheits_modus = (SPF_sicherheits_modus_e)schöpfer.sicherheits_modus;
        char* start_name = "Ausführen";
        if (dst_kmd_gesetzt(&kmd, "start"))
        {
            start_name = dst_kmd_wert(&kmd, "start");
        }
        else if (dst_kmd_gesetzt(&kmd, "s"))
        {
            start_name = dst_kmd_wert(&kmd, "s");
        }

        SPF_ir_modul_t* ir_modul = spf_senker_ausführen(senker);
        // Vor der Optimierung: das Einbetten verschiebt Aufrufe in andere Routinen
        spf_senker_selbst_prüfen(senker, bis_text(start_name != NULL ? start_name : ""));
        // Fehler des Senkers (z. B. noch nicht umgesetzte Konstrukte) beenden den Lauf, bevor die IR verwendet wird
        if (spf_diagnostik_hat_fehler(*senker->diagnostik))
        {
            sss_diagnosen_ausgeben(senker->diagnostik, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        // SSA-IR-Optimierungspipeline (gekoppelt an --modus, ueberschreibbar via --opt <0|1|2|s>)
        SPF_opt_stufe_e opt_stufe = spf_opt_stufe_von_modus(senker->sicherheits_modus);
        if (dst_kmd_gesetzt(&kmd, "opt"))
        {
            char* opt_str = dst_kmd_wert(&kmd, "opt");
            if (opt_str != NULL)
            {
                if (strcmp(opt_str, "0") == 0 || strcmp(opt_str, "O0") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_O0;
                }
                else if (strcmp(opt_str, "1") == 0 || strcmp(opt_str, "O1") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_O1;
                }
                else if (strcmp(opt_str, "2") == 0 || strcmp(opt_str, "O2") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_O2;
                }
                else if (strcmp(opt_str, "s") == 0 || strcmp(opt_str, "Os") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_OS;
                }
            }
        }
        if (ir_modul == NULL || !spf_opt_modul_ausführen(
                schöpfer.pspeicher, &schöpfer, ir_modul, opt_stufe, gesamt_diag, NULL))
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        if (dst_kmd_gesetzt(&kmd, "ir"))
        {
            fprintf(stdout, "--- SSA-IR ---\n");
            spf_ir_modul_ausgeben(ir_modul, stdout);
        }

        // Backend-Auswahl (vm oder x64)
        w32 nutze_x64 = false;
        SPF_x64_ziel_e x64_ziel = spf_x64_ziel_host();
        if (dst_kmd_gesetzt(&kmd, "backend"))
        {
            char* b_str = dst_kmd_wert(&kmd, "backend");
            if (b_str != NULL && (strcmp(b_str, "x64") == 0 || strcmp(b_str, "x86_64") == 0 || strcmp(b_str, "nativ") == 0))
            {
                nutze_x64 = true;
            }
            else if (b_str != NULL && strcmp(b_str, "vm") != 0)
            {
                fprintf(stderr, "Fehler: Unbekanntes Backend '%s' (erlaubt: vm, x64).\n", b_str);
                rückgabe_code = 1;
                goto aufräumen;
            }
        }
        // `--ziel` ist oben geprüft und im Schöpfer festgehalten
        if (dst_kmd_gesetzt(&kmd, "ziel"))
        {
            x64_ziel = schöpfer.ziel_sysv ? SPF_X64_ZIEL_SYSV : SPF_X64_ZIEL_WIN64;
        }

        if (nutze_x64)
        {
            char* ausgabe_pfad = "";
            if (dst_kmd_gesetzt(&kmd, "o"))
            {
                ausgabe_pfad = dst_kmd_wert(&kmd, "o");
            }
            else if (dst_kmd_gesetzt(&kmd, "ausgabe"))
            {
                ausgabe_pfad = dst_kmd_wert(&kmd, "ausgabe");
            }

            w32 nur_prüfen = dst_kmd_gesetzt(&kmd, "check");
            w32 nur_objekt = dst_kmd_gesetzt(&kmd, "c") || dst_kmd_gesetzt(&kmd, "nur-objekt");
            w32 als_bib = dst_kmd_gesetzt(&kmd, "bib");

            if (als_bib && nur_objekt)
            {
                fprintf(stderr, "Fehler: --bib und -c schließen sich aus.\n");
                rückgabe_code = 1;
                goto aufräumen;
            }

            if (!nur_prüfen && (ausgabe_pfad == NULL || ausgabe_pfad[0] == '\0'))
            {
                fprintf(stderr, "Fehler: --backend x64 erfordert eine Ausgabedatei über -o <datei>.\n");
                rückgabe_code = 1;
                goto aufräumen;
            }

            if (start_name != NULL && start_name[0] != '\0')
            {
                SPF_ir_routine_t* start_r = spf_ir_routine_suchen(ir_modul, bis_text(start_name));
                if (start_r != NULL)
                {
                    ir_modul->haupt_routine_id = start_r->id;
                }
                else if (!nur_objekt && !nur_prüfen && !als_bib)
                {
                    fprintf(stderr, "Fehler: Startroutine '%s' wurde nicht gefunden.\n", start_name);
                    rückgabe_code = 1;
                    goto aufräumen;
                }
            }

            SPF_backend_t backend = spf_x64_backend_für_ziel(x64_ziel);
            SPF_x64_artefakt_t* x64_art = (SPF_x64_artefakt_t*)backend.Übersetzen(
                schöpfer.pspeicher, ir_modul, gesamt_diag);
            if (x64_art == NULL)
            {
                sss_diagnosen_ausgeben(gesamt_diag, stderr);
                rückgabe_code = 1;
                goto aufräumen;
            }

            if (nur_prüfen)
            {
                if (hat_dekl)
                {
                    BIS_text_t header_txt = {0};
                    if (!spf_c_dekl_erzeugen(schöpfer.pspeicher, semantik, bis_text(dekl_pfad), &header_txt, gesamt_diag))
                    {
                        sss_diagnosen_ausgeben(gesamt_diag, stderr);
                        rückgabe_code = 1;
                        goto aufräumen;
                    }
                    if (!bis_bs_datei_schreiben(&bs, bis_text(dekl_pfad), header_txt))
                    {
                        fprintf(stderr, "Fehler: C-Header '%s' konnte nicht geschrieben werden.\n", dekl_pfad);
                        rückgabe_code = 1;
                        goto aufräumen;
                    }
                    fprintf(stdout, "C-Header erstellt: %s\n", dekl_pfad);
                }
                fprintf(stdout, "Prüfung erfolgreich (0 Fehler, x64-Backend: %u Bytes Code).\n",
                    x64_art->statistik.code_bytes);
                goto aufräumen;
            }

            if (hat_dekl)
            {
                BIS_text_t header_txt = {0};
                if (!spf_c_dekl_erzeugen(schöpfer.pspeicher, semantik, bis_text(dekl_pfad), &header_txt, gesamt_diag))
                {
                    sss_diagnosen_ausgeben(gesamt_diag, stderr);
                    rückgabe_code = 1;
                    goto aufräumen;
                }
                if (!bis_bs_datei_schreiben(&bs, bis_text(dekl_pfad), header_txt))
                {
                    fprintf(stderr, "Fehler: C-Header '%s' konnte nicht geschrieben werden.\n", dekl_pfad);
                    rückgabe_code = 1;
                    goto aufräumen;
                }
                fprintf(stdout, "C-Header erstellt: %s\n", dekl_pfad);
            }

            if (nur_objekt)
            {
                if (!spf_x64_objekt_schreiben(&bs, x64_art, bis_text(ausgabe_pfad)))
                {
                    fprintf(stderr, "Fehler: Objektdatei '%s' konnte nicht geschrieben werden.\n", ausgabe_pfad);
                    rückgabe_code = 1;
                    goto aufräumen;
                }
                fprintf(stdout, "Objektdatei erstellt: %s (%llu Bytes)\n",
                    ausgabe_pfad, (unsigned long long)x64_art->objekt.größe);
                goto aufräumen;
            }

            if (als_bib)
            {
                if (!spf_x64_bibliothek_verknüpfen(schöpfer.pspeicher, &bs, x64_art, bis_text(ausgabe_pfad), gesamt_diag))
                {
                    sss_diagnosen_ausgeben(gesamt_diag, stderr);
                    rückgabe_code = 1;
                    goto aufräumen;
                }
                fprintf(stdout, "Bibliothek erstellt: %s\n", ausgabe_pfad);
                goto aufräumen;
            }

            if (!spf_x64_verknüpfen(schöpfer.pspeicher, &bs, x64_art, bis_text(ausgabe_pfad), gesamt_diag))
            {
                sss_diagnosen_ausgeben(gesamt_diag, stderr);
                rückgabe_code = 1;
                goto aufräumen;
            }
            fprintf(stdout, "Ausführbare Datei erstellt: %s\n", ausgabe_pfad);
            goto aufräumen;
        }

        if (dst_kmd_gesetzt(&kmd, "bib"))
        {
            fprintf(stderr, "Fehler: --bib erfordert --backend x64.\n");
            rückgabe_code = 1;
            goto aufräumen;
        }

        if (hat_dekl)
        {
            BIS_text_t header_txt = {0};
            if (!spf_c_dekl_erzeugen(schöpfer.pspeicher, semantik, bis_text(dekl_pfad), &header_txt, gesamt_diag))
            {
                sss_diagnosen_ausgeben(gesamt_diag, stderr);
                rückgabe_code = 1;
                goto aufräumen;
            }
            if (!bis_bs_datei_schreiben(&bs, bis_text(dekl_pfad), header_txt))
            {
                fprintf(stderr, "Fehler: C-Header '%s' konnte nicht geschrieben werden.\n", dekl_pfad);
                rückgabe_code = 1;
                goto aufräumen;
            }
            fprintf(stdout, "C-Header erstellt: %s\n", dekl_pfad);
            goto aufräumen;
        }

        // IR-Verifier & Bytecode-Übersetzung über SPF_backend_t
        SPF_backend_t backend = spf_vm_backend();
        void* artefakt = backend.Übersetzen(schöpfer.pspeicher, ir_modul, gesamt_diag);
        if (artefakt == NULL)
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        if (dst_kmd_gesetzt(&kmd, "check"))
        {
            fprintf(stdout, "Pruefung erfolgreich (0 Fehler).\n");
            goto aufräumen;
        }

        SPF_ir_routine_t* start_r = spf_ir_routine_suchen(ir_modul, bis_text(start_name));
        g32 start_id = start_r != NULL ? start_r->id : ir_modul->haupt_routine_id;
        // Vor den fremden Routinen prüfen: die Fadenbibliothek ruft selbst fremden Code
        if (!bis_bs_hat_fäden() && spf_ir_fäden_erreichbar(schöpfer.pspeicher, ir_modul, start_id))
        {
            fprintf(stderr, "Fehler: Das Programm startet Fäden. Fäden gibt es auf dieser Plattform (WebAssembly) nicht.\n");
            rückgabe_code = 1;
            goto aufräumen;
        }
        SPF_ir_routine_t* fremd = spf_ir_fremd_ausdrücklich_erreichbar(schöpfer.pspeicher, ir_modul, start_id);
        if (fremd != NULL && !bis_bs_hat_fremden_code())
        {
            fprintf(stderr,
                "Fehler: Die fremde Routine »%.*s« ist von '%s' aus erreichbar, aber fremde Aufrufe gibt es "
                "auf dieser Plattform (WebAssembly) nicht.\n",
                (int)fremd->fremd_symbol.größe, fremd->fremd_symbol.daten, start_name);
            rückgabe_code = 1;
            goto aufräumen;
        }
        if (fremd != NULL && schöpfer.ziel_sysv != (spf_x64_ziel_host() == SPF_X64_ZIEL_SYSV))
        {
            fprintf(stderr,
                "Fehler: Die fremde Routine »%.*s« ist erreichbar, aber das Ziel (--ziel %s) weicht vom Host (%s) ab. "
                "In der VM laufen fremde Aufrufe nur für den Host.\n",
                (int)fremd->fremd_symbol.größe, fremd->fremd_symbol.daten,
                schöpfer.ziel_sysv ? "sysv" : "win64", schöpfer.ziel_sysv ? "win64" : "sysv");
            rückgabe_code = 1;
            goto aufräumen;
        }
        if (fremd != NULL && fremd_erlaubnis == NULL)
        {
            fprintf(stderr,
                "Fehler: Die fremde Routine »%.*s« ist von '%s' aus erreichbar, aber »--ohne-fremd« verbietet fremden Code.\n",
                (int)fremd->fremd_symbol.größe, fremd->fremd_symbol.daten, start_name);
            rückgabe_code = 1;
            goto aufräumen;
        }

        fprintf(stdout, "\n--- Ausführung ---\n");
        if (spf_schöpfer_ausführung_begonnen(&schöpfer, dateiname, bis_text(start_name)) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(&schöpfer))
        {
            rückgabe_code = 1;
            goto aufräumen;
        }
        SPF_backend_optionen_t vm_opt = {
            .max_schritte = 0,
            .speicher_größe = 0,
            .ausgabe = stdout,
            .ausgabe_puffer = NULL,
            .fremd = fremd_erlaubnis,
            .beende_prozess = true,
        };
        SPF_backend_ergebnis_t erg = backend.Ausführen(schöpfer.pspeicher, artefakt, bis_text(start_name), vm_opt);
        spf_schöpfer_ausführung_beendet(&schöpfer, dateiname, bis_text(start_name), erg.erfolgreich, erg.rückgabe_ganz);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "Laufzeitfehler: %.*s\n",
                (int)erg.fehler_text.größe, erg.fehler_text.daten != NULL ? erg.fehler_text.daten : "");
            rückgabe_code = 1;
            goto aufräumen;
        }

        fprintf(stdout, "\nErgebnis: %lld\n", (long long)erg.rückgabe_ganz);
    }

aufräumen:
    spf_fremd_freigeben(fremd_erlaubnis);
    if (pool != NULL)
    {
        bis_pool_zerstören(pool);
    }
    if (dst_kmd_gesetzt(&kmd, "zeit"))
    {
        n64 ende_ns = bis_bs_zeit_ns(&bs);
        fprintf(stdout, "Zeit: %.3f ms\n", bis_bs_zeit_differenz_ms(start_ns, ende_ns));
    }
    bis_speicher_arena_zerstören(&fspeicher);
    bis_speicher_arena_zerstören(&pspeicher);
    return rückgabe_code;
}
