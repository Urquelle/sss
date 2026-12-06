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
#include "spf/comptime.c"
#include "spf/parallel.c"
#include "spf/lsp.c"
#include "spf/repl.c"

static void
sss_hilfe_ausgeben(void)
{
    fprintf(stdout,
        "SSS Ersteller & Bytecode-VM\n"
        "Verwendung:\n"
        "  sss.exe [Optionen] <datei.sss> [weitere_dateien.sss ...]\n"
        "  sss.exe -r | --repl\n"
        "  sss.exe --lsp\n\n"
        "Optionen:\n"
        "  -r, --repl            Interaktive REPL-Sitzung auf der Bytecode-VM starten\n"
        "      --lsp             Language-Server (JSON-RPC über stdio) starten\n"
        "      --threads <N>     Anzahl Arbeiter-Fäden für parallele Pipeline (Standard: 1, 0 = automatisch)\n"
        "  -s, --start <Name>    Startroutine wählen (Standard: Ausführen)\n"
        "      --modus <Modus>   Sicherheitsprofil: debug (Standard), sicher, schnell, klein\n"
        "      --opt <Stufe>     IR-Optimierung: 0, 1, 2, s (Standard: abgeleitet aus --modus)\n"
        "      --ir              Typisierte SSA-IR ausgeben\n"
        "      --asb             Abstrakten Syntaxbaum (ASB) ausgeben\n"
        "      --check           Nur prüfen (Lexer, Parser, Semantik, Comptime, IR-Verifier)\n"
        "      --ereignisse      Pipeline-Ereignisse mit Zeitstempel protokollieren\n"
        "      --zeit            Ausführungszeit in Millisekunden ausgeben\n"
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
    dst_kmd_marke(&kmd, "ereignisse");
    dst_kmd_marke(&kmd, "zeit");
    dst_kmd_marke(&kmd, "h");
    dst_kmd_marke(&kmd, "hilfe");
    dst_kmd_param(&kmd, "s", "Ausführen");
    dst_kmd_param(&kmd, "start", "Ausführen");
    dst_kmd_param(&kmd, "modus", "debug");
    dst_kmd_param(&kmd, "opt", "");
    dst_kmd_param(&kmd, "threads", "1");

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

    int rückgabe_code = 0;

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
        if (dst_kmd_gesetzt(&kmd, "ir"))
        {
            repl->zeige_ir = true;
        }

        fprintf(stdout, "SSS REPL (Bytecode-VM) - Tippe :hilfe fuer Befehle, :ende zum Beenden.\n");
        char zeile_puffer[4096];
        while (!repl->beenden)
        {
            fprintf(stdout, ">> ");
            fflush(stdout);
            if (!bis_bs_konsole_zeile_lesen(&bs, zeile_puffer, (g64)sizeof(zeile_puffer), NULL))
            {
                break;
            }
            spf_repl_zeile_ausführen(repl, bis_text(zeile_puffer), stdout, NULL);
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

        if (spf_diagnostik_hat_meldungen(*gesamt_diag))
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        SEM_zone_t* system = spf_sem_zone(schöpfer.pspeicher, bis_text("system"), NULL);
        SEM_zone_t* global = spf_sem_zone(schöpfer.pspeicher, bis_text("global"), system);
        sem_system_zone_init(schöpfer.pspeicher, system);

        SEM_t* semantik = sem_neu(schöpfer.pspeicher, asb, system, global);
        sem_starten(&schöpfer, semantik, true);
        spf_diagnostik_übernehmen(schöpfer.pspeicher, gesamt_diag, semantik->diagnostik);

        if (spf_diagnostik_hat_meldungen(*gesamt_diag))
        {
            sss_diagnosen_ausgeben(gesamt_diag, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        // Compile-Time Execution (#!)
        SPF_comptime_optionen_t ct_opt = {
            .max_schritte = SPF_COMPTIME_STANDARD_FUEL,
            .ausgabe = stdout,
            .ausgabe_puffer = NULL,
        };
        if (!spf_comptime_ausführen(schöpfer.pspeicher, &schöpfer, asb, semantik, ct_opt))
        {
            sss_diagnosen_ausgeben(semantik->diagnostik, stderr);
            rückgabe_code = 1;
            goto aufräumen;
        }

        // AST -> typisierte SSA-IR
        SPF_senker_t* senker = spf_senker_erstellen(schöpfer.pspeicher);
        spf_senker_init(schöpfer.pspeicher, senker, &schöpfer, asb, semantik);
        if (dst_kmd_gesetzt(&kmd, "modus"))
        {
            char* modus_str = dst_kmd_wert(&kmd, "modus");
            if (modus_str != NULL)
            {
                if (strcmp(modus_str, "sicher") == 0 || strcmp(modus_str, "ReleaseSicher") == 0)
                {
                    senker->sicherheits_modus = SPF_SICHERHEIT_RELEASE_SICHER;
                }
                else if (strcmp(modus_str, "schnell") == 0 || strcmp(modus_str, "ReleaseSchnell") == 0)
                {
                    senker->sicherheits_modus = SPF_SICHERHEIT_RELEASE_SCHNELL;
                }
                else if (strcmp(modus_str, "klein") == 0 || strcmp(modus_str, "ReleaseKlein") == 0)
                {
                    senker->sicherheits_modus = SPF_SICHERHEIT_RELEASE_KLEIN;
                }
                else
                {
                    senker->sicherheits_modus = SPF_SICHERHEIT_DEBUG;
                }
            }
        }
        SPF_ir_modul_t* ir_modul = spf_senker_ausführen(senker);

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

        // IR-Verifier & Bytecode-Uebersetzung ueber SPF_backend_t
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

        char* start_name = "Ausführen";
        if (dst_kmd_gesetzt(&kmd, "start"))
        {
            start_name = dst_kmd_wert(&kmd, "start");
        }
        else if (dst_kmd_gesetzt(&kmd, "s"))
        {
            start_name = dst_kmd_wert(&kmd, "s");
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
