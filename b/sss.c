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
#include "dst/kmd.c"
#include "spf/schöpfer.c"
#include "spf/modul.c"
#include "spf/ereignis.c"
#include "spf/quelle.c"
#include "spf/spanne.c"
#include "spf/fehler.c"
#include "spf/diagnostik.c"
#include "spf/transformator.h"
#include "spf/treiber.h"
#include "spf/zone.c"
#include "spf/symbol.c"
#include "spf/datentyp.c"
#include "spf/zeichen.c"
#include "spf/glied.c"
#include "spf/lexer.c"
#include "spf/asb.c"
#include "spf/syntax.c"
#include "spf/semantik.c"
#include "spf/transformator.c"
#include "spf/treiber.c"

#include <windows.h>

#define INHALT_GRÖSSE MB(10)
char repl_inhalt[INHALT_GRÖSSE];

int main (int argc, char *argv[])
{
    SetConsoleOutputCP(CP_UTF8);

    size_t inhalt_versatz = 0;

    BIS_speicher_t pspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    BIS_betriebssystem_t bs = bis_bs();
    SPF_schöpfer_t schöpfer = spf_schöpfer(&pspeicher, &fspeicher, bs);

    SEM_zone_t* system = spf_sem_zone(schöpfer.pspeicher, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(schöpfer.pspeicher, bis_text("global"), system);
    sem_system_zone_init(schöpfer.pspeicher, system);

    w32 beenden = false;

    DST_kmd_t kmd = {0};

    dst_kmd_marke(&kmd, "r");
    dst_kmd_marke(&kmd, "repl");
    dst_kmd_param(&kmd, "s", "Ausführen");
    dst_kmd_param(&kmd, "start", "Ausführen");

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
            if (inhalt_versatz + 1 >= INHALT_GRÖSSE)
            {
                fprintf(stderr, "Fehler: REPL-Puffer voll.\n");
                break;
            }
            if (fgets(repl_inhalt + inhalt_versatz, (int)(INHALT_GRÖSSE - inhalt_versatz), stdin) == NULL)
            {
                break;
            }
            size_t gesamt_länge = strlen(repl_inhalt);
            inhalt_versatz = gesamt_länge > 0 ? gesamt_länge - 1 : 0;

            SPF_lexer_t* lexer = spf_lexer(schöpfer.fspeicher, quelle, bis_text(repl_inhalt));
            BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

            SPF_syntax_t* syntax = spf_syntax(&schöpfer, quelle, glieder);
            SYN_asb_t* asb = spf_syn_starten(syntax, 0);

            g32 anzahl_anweisungen = bis_feld_anzahl(asb->anweisungen);
            for (g32 i = 0; i < anzahl_anweisungen; ++i)
            {
                SYN_knoten_t* anweisung = bis_feld_zgr_element(asb->anweisungen, i);
                syn_anweisung_ausgeben(schöpfer.fspeicher, anweisung, 0, stdout);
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
                schöpfer.fspeicher->Zurücksetzen(schöpfer.fspeicher);
                continue;
            }

            SEM_t* semantik = sem_neu(schöpfer.fspeicher, asb, system, global);
            sem_starten(&schöpfer, semantik, false);

            IR_transformator_t* trans = ir_transformator(schöpfer.fspeicher);
            ir_transformator_init(trans, asb);
            ir_transformator_starten(schöpfer.fspeicher, trans);
            fprintf(stdout, "\n--- IR ---\n");
            ir_ausgeben(trans->ir_anweisungen, stdout);

            schöpfer.fspeicher->Zurücksetzen(schöpfer.fspeicher);
        }
    }
    else
    {
        if (dst_kmd_freie_werte_anzahl(&kmd) == 0)
        {
            fprintf(stderr, "Fehler: es wurde keine Datei übergeben.\n");
            return 1;
        }

        BIS_text_t dateiname = bis_text(dst_kmd_freier_wert(&kmd, 0));
        BIS_datei_t datei;
        if (!schöpfer.bs.DateiEinlesen(dateiname, &datei))
        {
            fprintf(stderr, "Fehler: Datei '%s' konnte nicht eingelesen werden.\n", dateiname.daten);
            return 1;
        }

        SYN_asb_t* asb = NULL;
        g32 anzahl_meldungen = 0;

        SPF_lexer_t* lexer = spf_lexer(schöpfer.pspeicher, dateiname, datei.inhalt);
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

        SPF_syntax_t* syntax = spf_syntax(&schöpfer, dateiname, glieder);
        asb = spf_syn_starten(syntax, 0);

        anzahl_meldungen = bis_feld_anzahl(syntax->diagnostik.meldungen);

#ifdef SSS_SYNTAX_ANALYSE
        fprintf(stdout, "Ausgabe des ASB:\n\n");
        syn_asb_ausgeben(schöpfer.fspeicher, asb, stdout);
        schöpfer.fspeicher->Zurücksetzen(schöpfer.fspeicher);
#endif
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

        SEM_t* semantik = sem_neu(schöpfer.pspeicher, asb, system, global);
        sem_starten(&schöpfer, semantik, true);
        anzahl_meldungen = bis_feld_anzahl(semantik->diagnostik->meldungen);
        if (anzahl_meldungen > 0)
        {
            for (g32 i = 0; i < anzahl_meldungen; ++i)
            {
                SPF_meldung_t* meldung = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
                spf_diagnostik_meldung_ausgeben(*meldung, stdout);
            }

            spf_diagnostik_meldungen_löschen(semantik->diagnostik);
            return 1;
        }

        IR_transformator_t* trans = ir_transformator(schöpfer.pspeicher);
        ir_transformator_init(trans, asb);
        ir_transformator_starten(schöpfer.pspeicher, trans);

        FILE* ir_ausgabe = fopen("ir.txt", "w");
        if (ir_ausgabe != NULL)
        {
            ir_ausgeben(trans->ir_anweisungen, ir_ausgabe);
            fclose(ir_ausgabe);
        }

        fprintf(stdout, "\n--- Ausführung ---\n");
        IR_treiber_t* treiber = ir_treiber(schöpfer.pspeicher);
        g32 erg = ir_treiber_starten(treiber, trans->ir_anweisungen);
        fprintf(stdout, "\nErgebnis: %d\n", erg);
    }

    bis_speicher_arena_zerstören(&fspeicher);
    bis_speicher_arena_zerstören(&pspeicher);
    return 0;
}
