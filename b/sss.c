#include "bis/feld.h"
#include "bis/speicher.c"
#include "bis/feld.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/kette.c"
#include "bis/text.c"
#include "bis/wert.c"
#include "bis/bs.c"
#include "dst/kmd.c"
#include "spf/schöpfer.c"
#include "spf/ereignis.c"
#include "spf/spanne.c"
#include "spf/fehler.c"
#include "spf/diagnostik.c"
#include "spf/zone.c"
#include "spf/operand.c"
#include "spf/symbol.c"
#include "spf/datentyp.c"
#include "spf/zeichen.c"
#include "spf/glied.c"
#include "spf/lexer.c"
#include "spf/asb.c"
#include "spf/syntax.c"
#include "spf/sem_asb.c"
#include "spf/semantik.c"
#include "spf/transformator.c"

#include <windows.h>

#define INHALT_GRÖSSE MB(10)
char repl_inhalt[INHALT_GRÖSSE];

int main (int argc, char *argv[])
{
    SetConsoleOutputCP(CP_UTF8);

    size_t inhalt_versatz = 0;

    BIS_speicher_t pspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebisystem_t bs = bis_bs();

    SPF_schöpfer_t schöpfer = spf_schöpfer(&pspeicher, &fspeicher, bs);

    SPF_sem_zone_t* system = spf_sem_zone(schöpfer.pspeicher, bis_text("system"), NULL);
    SPF_sem_zone_t* global = spf_sem_zone(schöpfer.pspeicher, bis_text("global"), system);
    spf_sem_system_zone_initialisieren(schöpfer.pspeicher, system);

    w32 beenden = false;

    DST_kmd_t kmd = {};

    dst_kmd_marke(&kmd, "r");
    dst_kmd_marke(&kmd, "repl");
    dst_kmd_param(&kmd, "s", "ausführen");
    dst_kmd_param(&kmd, "start", "ausführen");

    w32 repl = false;
    if (!dst_kmd_einlesen(&kmd, argc, argv))
    {
        //
    }

    if (dst_kmd_gesetzt(&kmd, "r") || dst_kmd_gesetzt(&kmd, "repl"))
    {
        BIS_text_t quelle = bis_text("<repl>");
        while (!beenden)
        {
            fprintf(stdout, "\n>> ");
            fgets(repl_inhalt + inhalt_versatz, INHALT_GRÖSSE, stdin);
            inhalt_versatz = strlen(repl_inhalt) - 1;

            SPF_lexer_t* lexer = spf_lexer(schöpfer.fspeicher, quelle, bis_text(repl_inhalt));
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

            SPF_syntax_t* syntax = spf_syntax(&schöpfer, quelle, glieder);
            SPF_syn_asb_t asb = spf_syn_starten(syntax, 0);

            g32 anzahl_anweisungen = bis_feld_anzahl(asb.anweisungen);
            for (g32 i = 0; i < anzahl_anweisungen; ++i)
            {
                SPF_syn_knoten_t* anweisung = bis_feld_zgr_element(asb.anweisungen, i);
                spf_syn_anweisung_ausgeben(schöpfer.fspeicher, anweisung, 0, stdout);
            }

            g32 anzahl_meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
            if (anzahl_meldungen > 0)
            {
                for (g32 i = 0; i < anzahl_meldungen; ++i)
                {
                    SPF_meldung_t* meldung = bis_feld_zgr_element(syntax->diagnostik.meldungen, i);
                    spf_diagnostik_meldung_ausgeben(*meldung, stdout);
                }

                spf_diagnostik_meldungen_löschen(&syntax->diagnostik);
                continue;
            }

            SPF_semantik_t* semantik = spf_semantik(schöpfer.fspeicher, &asb, system, global);
            SPF_sem_asb_t* sem_asb = spf_sem_starten(&schöpfer, semantik, false);

            schöpfer.fspeicher->Zurücksetzen(schöpfer.fspeicher);
        }
    }
    else
    {
        if (dst_kmd_freie_werte_anzahl(&kmd) == 0)
        {
            fprintf(stdout, "Fehler: es wurde keine Datei übergeben.\n");
            exit(1);
        }

        BIS_text_t dateiname = bis_text(dst_kmd_freier_wert(&kmd, 0));
        BIS_datei_t datei;
        if (!schöpfer.bs.DateiEinlesen(dateiname, &datei))
        {
            // fehler ausgaben
            exit(1);
        }

        SPF_lexer_t* lexer = spf_lexer(schöpfer.pspeicher, dateiname, datei.inhalt);
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

        SPF_syntax_t* syntax = spf_syntax(&schöpfer, dateiname, glieder);
        SPF_syn_asb_t asb = spf_syn_starten(syntax, 0);

#ifdef SSS_SYNTAX_ANALYSE
        fprintf(stdout, "Ausgabe des ASB:\n\n");
        spf_syn_asb_ausgeben(schöpfer.fspeicher, &asb, stdout);
        schöpfer.fspeicher->Zurücksetzen(schöpfer.fspeicher);
#endif

        g32 anzahl_meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
        if (anzahl_meldungen > 0)
        {
            for (g32 i = 0; i < anzahl_meldungen; ++i)
            {
                SPF_meldung_t* meldung = bis_feld_zgr_element(syntax->diagnostik.meldungen, i);
                spf_diagnostik_meldung_ausgeben(*meldung, stdout);
            }

            spf_diagnostik_meldungen_löschen(&syntax->diagnostik);
            exit(1);
        }

        SPF_semantik_t* semantik = spf_semantik(schöpfer.pspeicher, &asb, system, global);
        spf_sem_system_zone_initialisieren(schöpfer.pspeicher, semantik->system);
        SPF_sem_asb_t* sem_asb = spf_sem_starten(&schöpfer, semantik, true);

        anzahl_meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);
        if (anzahl_meldungen > 0)
        {
            for (g32 i = 0; i < anzahl_meldungen; ++i)
            {
                SPF_meldung_t* meldung = bis_feld_zgr_element(syntax->diagnostik.meldungen, i);
                spf_diagnostik_meldung_ausgeben(*meldung, stdout);
            }

            spf_diagnostik_meldungen_löschen(&syntax->diagnostik);
        }
    }

    return 0;
}
