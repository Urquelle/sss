#ifndef __SSS_FUZZ_KERN_H__
#define __SSS_FUZZ_KERN_H__

#include "bis/bs.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/comptime.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"
#include "spf/opt.h"
#include "spf/lexer.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/zone.h"

#include <stddef.h>
#include <string.h>

#define SSS_FUZZ_MAX_EINGABE_GRÖSSE ((size_t)32768)
#define SSS_FUZZ_COMPTIME_FUEL      ((n64)2000)

static w32
sss_fuzz_sandbox_datei_einlesen(BIS_text_t dateiname, BIS_datei_t* erg)
{
    (void)dateiname;
    (void)erg;
    return false;
}

static w32
sss_fuzz_sandbox_datei_schreiben(BIS_text_t dateiname, BIS_text_t inhalt)
{
    (void)dateiname;
    (void)inhalt;
    return false;
}

static w32
sss_fuzz_sandbox_datei_existiert(BIS_text_t dateiname)
{
    (void)dateiname;
    return false;
}

static w32
sss_fuzz_sandbox_datei_löschen(BIS_text_t dateiname)
{
    (void)dateiname;
    return false;
}

static inline void
sss_fuzz_eingabe_prüfen(const n8* daten, size_t größe)
{
    if (daten == NULL || größe > SSS_FUZZ_MAX_EINGABE_GRÖSSE)
    {
        return;
    }

    BIS_speicher_t pspeicher = bis_speicher_arena_mit_größe(BIS_SPEICHER_MERKMAL_0, KB(64));
    BIS_speicher_t fspeicher = bis_speicher_arena_mit_größe(BIS_SPEICHER_MERKMAL_0, KB(32));

    // Sandboxed OS: kein Zugriff auf echtes Dateisystem (z. B. ueber #lade/#import)
    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiEinlesen = sss_fuzz_sandbox_datei_einlesen;
    bs.DateiSchreiben = sss_fuzz_sandbox_datei_schreiben;
    bs.DateiExistiert = sss_fuzz_sandbox_datei_existiert;
    bs.DateiLöschen = sss_fuzz_sandbox_datei_löschen;

    SPF_schöpfer_t schöpfer = spf_schöpfer(&pspeicher, &fspeicher, bs);

    char* kopie = (char*)pspeicher.Anfordern(&pspeicher, (g64)größe + 1);
    if (kopie == NULL)
    {
        bis_speicher_arena_zerstören(&fspeicher);
        bis_speicher_arena_zerstören(&pspeicher);
        return;
    }

    if (größe > 0)
    {
        memcpy(kopie, daten, größe);
    }
    kopie[größe] = '\0';

    BIS_text_t quelle = {
        .daten = kopie,
        .größe = (g32)größe,
        .länge = 0,
    };
    quelle.länge = bis_text_länge(quelle);

    BIS_text_t dateiname = bis_text("<fuzz.sss>");
    SPF_diagnostik_t* gesamt_diag = spf_diagnostik(&pspeicher);

    // 1. Lexer
    SPF_lexer_t* lexer = spf_lexer(&pspeicher, dateiname, quelle);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(&pspeicher, gesamt_diag, &lexer->diagnostik);

    // 2. Parser / Syntax (muss auch bei Lexer-Fehlern absturzfrei bleiben)
    SPF_syntax_t* syntax = spf_syntax(&schöpfer, dateiname, glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    spf_diagnostik_übernehmen(&pspeicher, gesamt_diag, &syntax->diagnostik);

    // 3. Semantik (muss fuer LSP auch bei defektem ASB absturzfrei bleiben)
    SEM_zone_t* system = spf_sem_zone(&pspeicher, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&pspeicher, bis_text("global"), system);
    sem_system_zone_init(&pspeicher, system);

    SEM_t* semantik = sem_neu(&pspeicher, asb, system, global);
    sem_starten(&schöpfer, semantik, false);
    spf_diagnostik_übernehmen(&pspeicher, gesamt_diag, semantik->diagnostik);

    // Deterministische Diagnose-Sortierung pruefen
    spf_diagnostik_sortieren(gesamt_diag);

    // 4. Wenn fehlerfrei: Comptime (#!) mit engem Fuel-Limit -> IR-Lowering -> IR-Verifier
    if (!spf_diagnostik_hat_meldungen(*gesamt_diag))
    {
        SPF_comptime_optionen_t ct_opt = {
            .max_schritte = SSS_FUZZ_COMPTIME_FUEL,
            .ausgabe = NULL,
            .ausgabe_puffer = NULL,
        };
        if (spf_comptime_ausführen(&pspeicher, &schöpfer, asb, semantik, ct_opt))
        {
            SPF_senker_t* senker = spf_senker_erstellen(&pspeicher);
            spf_senker_init(&pspeicher, senker, &schöpfer, asb, semantik);
            SPF_ir_modul_t* ir_modul = spf_senker_ausführen(senker);
            if (ir_modul != NULL)
            {
                if (spf_ir_modul_prüfen(&pspeicher, ir_modul, gesamt_diag))
                {
                    (void)spf_opt_modul_ausführen(
                        &pspeicher, &schöpfer, ir_modul, SPF_OPT_STUFE_O2, gesamt_diag, NULL);
                }
            }
        }
    }

    bis_speicher_arena_zerstören(&fspeicher);
    bis_speicher_arena_zerstören(&pspeicher);
}

#endif
