#include "spf/repl.h"

#include "spf/comptime.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"
#include "spf/lexer.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/zone.h"

#include <ctype.h>
#include <stdio.h>
#include <string.h>

static void
repl_text_ausgeben(BIS_speicher_t* speicher, FILE* ausgabe, SPF_ausgabe_puffer_t* puffer, const char* text)
{
    size_t len = strlen(text);
    if (ausgabe != NULL && len > 0)
    {
        fwrite(text, 1, len, ausgabe);
    }
    if (puffer != NULL && speicher != NULL)
    {
        for (size_t i = 0; i < len; ++i)
        {
            bis_sf_hinzufügen(speicher, puffer, text[i]);
        }
    }
}

static BIS_text_t
repl_trimmen(BIS_text_t text)
{
    if (text.daten == NULL || text.größe <= 0)
    {
        return bis_text("");
    }

    g64 start = 0;
    g64 ende = text.größe;
    while (start < ende && isspace((unsigned char)text.daten[start]))
    {
        start += 1;
    }
    while (ende > start && isspace((unsigned char)text.daten[ende - 1]))
    {
        ende -= 1;
    }

    BIS_text_t erg = {
        .daten = text.daten + start,
        .größe = ende - start,
        .länge = ende - start,
    };
    return erg;
}

static w32
repl_ist_nur_ausdruck_kandidat(BIS_text_t getrimmt)
{
    if (getrimmt.größe <= 0)
    {
        return false;
    }

    // Deklarationen, Bloecke, Kontrollfluss oder Praeprozessor-Anweisungen sind keine Ausdruecke
    char letztes = getrimmt.daten[getrimmt.größe - 1];
    if (letztes == '.' || letztes == '}')
    {
        return false;
    }
    if (getrimmt.daten[0] == '#')
    {
        // #! Ausdruck ist ein Ausdruck, #ausgabe/#import/#lade nicht
        if (getrimmt.größe >= 2 && getrimmt.daten[1] == '!')
        {
            return true;
        }
        return false;
    }

    for (g64 i = 0; i < getrimmt.größe; ++i)
    {
        if (getrimmt.daten[i] == '|')
        {
            return false;
        }
    }

    return true;
}

// Bei Deklarationen und Anweisungen darf der Schlusspunkt fehlen; Parser und Verlauf brauchen ihn.
// Er kommt auf eine eigene Zeile, damit ihn kein Kommentar verschluckt.
static BIS_text_t
repl_mit_schlusspunkt(SPF_schöpfer_t* schöpfer, BIS_speicher_t* speicher, BIS_text_t eingabe)
{
    SPF_lexer_t* lexer = spf_lexer(speicher, bis_text("<repl>"), eingabe);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    g32 anzahl = bis_feld_anzahl(glieder); // das letzte Glied ist das Dateiende
    if (anzahl < 2)
    {
        return eingabe;
    }
    SPF_glied_t* letztes = bis_feld_zgr_element(glieder, anzahl - 2);
    if (letztes->art == SPF_GLIED_PUNKT || letztes->art == SPF_GLIED_GKLAMMER_ZU)
    {
        return eingabe;
    }

    char* buf = (char*)speicher->Anfordern(speicher, eingabe.größe + 3);
    memcpy(buf, eingabe.daten, (size_t)eingabe.größe);
    memcpy(buf + eingabe.größe, "\n.", 3);
    return bis_text(buf);
}

static char*
repl_quelltext_bauen(
    BIS_speicher_t* speicher,
    SPF_repl_t* repl,
    BIS_text_t zusatz_oben,
    BIS_text_t ausführen_rumpf)
{
    n64 verlauf_len = bis_sf_anzahl(&repl->verlauf);
    const char* rahmen_start = "\nAusführen || () {\n";
    const char* rahmen_ende  = "\n}\n";

    g64 gesamt = (g64)verlauf_len + 1 + zusatz_oben.größe + 1 +
                 (g64)strlen(rahmen_start) + ausführen_rumpf.größe + (g64)strlen(rahmen_ende) + 1;
    char* buf = (char*)speicher->Anfordern(speicher, gesamt);
    g64 pos = 0;

    for (n64 i = 0; i < verlauf_len; ++i)
    {
        buf[pos++] = bis_sf_wert(&repl->verlauf, i);
    }
    if (zusatz_oben.größe > 0)
    {
        buf[pos++] = '\n';
        memcpy(buf + pos, zusatz_oben.daten, (size_t)zusatz_oben.größe);
        pos += zusatz_oben.größe;
        buf[pos++] = '\n';
    }

    size_t rs_len = strlen(rahmen_start);
    memcpy(buf + pos, rahmen_start, rs_len);
    pos += (g64)rs_len;

    if (ausführen_rumpf.größe > 0)
    {
        memcpy(buf + pos, ausführen_rumpf.daten, (size_t)ausführen_rumpf.größe);
        pos += ausführen_rumpf.größe;
    }

    size_t re_len = strlen(rahmen_ende);
    memcpy(buf + pos, rahmen_ende, re_len);
    pos += (g64)re_len;
    buf[pos] = '\0';
    return buf;
}

static void
repl_verlauf_anhängen(SPF_repl_t* repl, BIS_text_t zeile)
{
    for (g64 i = 0; i < zeile.größe; ++i)
    {
        bis_sf_hinzufügen(repl->pspeicher, &repl->verlauf, zeile.daten[i]);
    }
    bis_sf_hinzufügen(repl->pspeicher, &repl->verlauf, '\n');
}

SPF_repl_t*
spf_repl_erstellen(BIS_speicher_t* pspeicher)
{
    if (pspeicher == NULL)
    {
        return NULL;
    }

    SPF_repl_t* erg = (SPF_repl_t*)pspeicher->Anfordern(pspeicher, (g64)sizeof(SPF_repl_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_repl_t));
    }
    return erg;
}

void
spf_repl_init(
    BIS_speicher_t* pspeicher,
    BIS_speicher_t* fspeicher,
    BIS_betriebssystem_t bs,
    SPF_repl_t* repl)
{
    if (repl == NULL)
    {
        return;
    }

    memset(repl, 0, sizeof(SPF_repl_t));
    repl->pspeicher = pspeicher;
    repl->fspeicher = fspeicher;
    repl->bs = bs;
    bis_sf_init(&repl->verlauf);
    repl->zeige_ir = false;
    repl->beenden = false;
    repl->max_schritte = 1000000ULL;
#if defined(_WIN32) || defined(WIN32)
    repl->ziel_sysv = false;
#else
    repl->ziel_sysv = true;
#endif
}

SPF_repl_ergebnis_t
spf_repl_zeile_ausführen(
    SPF_repl_t* repl,
    BIS_text_t zeile,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer)
{
    SPF_repl_ergebnis_t erg = {0};
    if (repl == NULL || repl->fspeicher == NULL)
    {
        return erg;
    }

    BIS_text_t getrimmt = repl_trimmen(zeile);
    if (getrimmt.größe == 0)
    {
        erg.erfolgreich = true;
        return erg;
    }

    // REPL-Kommandos beginnen mit ':'
    if (getrimmt.daten[0] == ':')
    {
        erg.ist_befehl = true;
        erg.erfolgreich = true;

        if (bis_text_ist_gleich(getrimmt, bis_text(":ende")) ||
            bis_text_ist_gleich(getrimmt, bis_text(":q")) ||
            bis_text_ist_gleich(getrimmt, bis_text(":beenden")))
        {
            repl->beenden = true;
            erg.beenden = true;
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":leeren")))
        {
            bis_sf_leeren(&repl->verlauf);
            repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer, "REPL-Verlauf geleert.\n");
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":ir")))
        {
            repl->zeige_ir = !repl->zeige_ir;
            repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer,
                repl->zeige_ir ? "IR-Ausgabe aktiviert.\n" : "IR-Ausgabe deaktiviert.\n");
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":hilfe")))
        {
            repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer,
                "SSS REPL-Befehle:\n"
                "  :hilfe   - Diese Hilfe anzeigen\n"
                "  :leeren  - Verlauf (Variablen & Routinen) zuruecksetzen\n"
                "  :ir      - SSA-IR Ausgabe ein-/ausschalten\n"
                "  :ende    - REPL beenden (auch :q)\n");
            return erg;
        }

        repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer,
            "Unbekannter Befehl. Tippe :hilfe fuer eine Uebersicht.\n");
        erg.erfolgreich = false;
        return erg;
    }

    // Fluechtige Arena mit Checkpoint schuetzen (0 Memory-Leaks im Dauerbetrieb!)
    BIS_speicher_marke_t marke = bis_speicher_marke(repl->fspeicher);
    SPF_schöpfer_t schöpfer = spf_schöpfer(repl->fspeicher, repl->fspeicher, repl->bs);
    schöpfer.ziel_sysv = repl->ziel_sysv;

    w32 ausdruck_modus = repl_ist_nur_ausdruck_kandidat(getrimmt);
    w32 ist_ausgabe_anweisung = (getrimmt.größe >= 8 && strncmp(getrimmt.daten, "#ausgabe", 8) == 0);
    w32 in_verlauf_speichern = false;

    char* quelltext = NULL;
    if (ausdruck_modus)
    {
        // Ausdruck direkt auswerten und ausgeben: #ausgabe (<eingabe>)
        g64 rlen = 10 + getrimmt.größe + 2;
        char* rumpf = (char*)repl->fspeicher->Anfordern(repl->fspeicher, rlen + 1);
        memcpy(rumpf, "#ausgabe (", 10);
        memcpy(rumpf + 10, getrimmt.daten, (size_t)getrimmt.größe);
        rumpf[10 + getrimmt.größe] = ')';
        rumpf[11 + getrimmt.größe] = '\0';
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, bis_text(""), bis_text(rumpf));
    }
    else if (ist_ausgabe_anweisung)
    {
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, bis_text(""), getrimmt);
    }
    else
    {
        // Pruefe ob Eingabe selbst eine Deklaration/Routine/Typ ist -> auf Top-Level
        getrimmt = repl_mit_schlusspunkt(&schöpfer, repl->fspeicher, getrimmt);
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, getrimmt, bis_text(""));
        in_verlauf_speichern = true;
    }

    BIS_text_t quelle = bis_text("<repl>");
    SPF_lexer_t* lexer = spf_lexer(repl->fspeicher, quelle, bis_text(quelltext));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

    SPF_syntax_t* syntax = spf_syntax(&schöpfer, quelle, glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);

    SPF_diagnostik_t* gesamt_diag = spf_diagnostik(repl->fspeicher);
    spf_diagnostik_übernehmen(repl->fspeicher, gesamt_diag, &lexer->diagnostik);
    spf_diagnostik_übernehmen(repl->fspeicher, gesamt_diag, &syntax->diagnostik);

    SEM_t* sem = NULL;
    if (!spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
    {
        SEM_zone_t* system = spf_sem_zone(repl->fspeicher, bis_text("system"), NULL);
        sem_system_zone_init(repl->fspeicher, system);
        SEM_zone_t* global = spf_sem_zone(repl->fspeicher, bis_text("global"), system);

        sem = sem_neu(repl->fspeicher, asb, system, global);
        sem_starten(&schöpfer, sem, true);
        spf_diagnostik_übernehmen(repl->fspeicher, gesamt_diag, sem->diagnostik);
    }

    SPF_ausgabe_puffer_t lokaler_puffer = {0};
    bis_sf_init(&lokaler_puffer);

    if (!spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
    {
        SPF_comptime_optionen_t ct_opt = {
            .max_schritte = SPF_COMPTIME_STANDARD_FUEL,
            .ausgabe = ausgabe,
            .ausgabe_puffer = ausgabe_puffer != NULL ? &lokaler_puffer : NULL,
            .fremd = repl->fremd,
        };
        // Nur die neuen Meldungen übernehmen: die Warnungen der Semantik sind schon da
        g32 vorher = bis_feld_anzahl(sem->diagnostik->meldungen);
        spf_comptime_ausführen(repl->fspeicher, &schöpfer, asb, sem, ct_opt);
        for (g32 i = vorher; i < bis_feld_anzahl(sem->diagnostik->meldungen); ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, i);
            spf_diagnostik_melden(repl->fspeicher, gesamt_diag, m);
        }
    }

    // Warnungen allein halten die Eingabe nicht auf
    if (spf_diagnostik_hat_meldungen(*gesamt_diag) && !spf_diagnostik_hat_abbruchgrund(*gesamt_diag) && ausgabe != NULL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(gesamt_diag->meldungen); ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(gesamt_diag->meldungen, i);
            spf_diagnostik_meldung_ausgeben(*m, ausgabe);
        }
    }

    if (spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
    {
        g32 anz = bis_feld_anzahl(gesamt_diag->meldungen);
        erg.fehler_anzahl = anz;
        erg.erfolgreich = false;
        if (ausgabe != NULL)
        {
            for (g32 i = 0; i < anz; ++i)
            {
                SPF_meldung_t* m = bis_feld_zgr_element(gesamt_diag->meldungen, i);
                spf_diagnostik_meldung_ausgeben(*m, ausgabe);
            }
        }
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    SPF_senker_t* senker = spf_senker_erstellen(repl->fspeicher);
    spf_senker_init(repl->fspeicher, senker, &schöpfer, asb, sem);
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);

    if (repl->zeige_ir && ausgabe != NULL)
    {
        fprintf(ausgabe, "\n--- IR ---\n");
        spf_ir_modul_ausgeben(modul, ausgabe);
    }

    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(repl->fspeicher, modul, gesamt_diag);
    if (artefakt == NULL)
    {
        erg.erfolgreich = false;
        erg.fehler_anzahl = bis_feld_anzahl(gesamt_diag->meldungen);
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    SPF_backend_optionen_t vm_opt = {
        .max_schritte = repl->max_schritte > 0 ? repl->max_schritte : 1000000ULL,
        .speicher_größe = 0,
        .ausgabe = ausgabe,
        .ausgabe_puffer = ausgabe_puffer != NULL ? &lokaler_puffer : NULL,
        .fremd = repl->fremd,
    };
    SPF_backend_ergebnis_t vm_erg = vm.Ausführen(repl->fspeicher, artefakt, bis_text("Ausführen"), vm_opt);

    if (ausgabe_puffer != NULL)
    {
        n64 p_anz = bis_sf_anzahl(&lokaler_puffer);
        for (n64 i = 0; i < p_anz; ++i)
        {
            bis_sf_hinzufügen(repl->pspeicher, ausgabe_puffer, bis_sf_wert(&lokaler_puffer, i));
        }
    }

    if (!vm_erg.erfolgreich)
    {
        erg.erfolgreich = false;
        erg.fehler_anzahl = 1;
        char fbuf[256];
        snprintf(fbuf, sizeof(fbuf), "Laufzeitfehler: %.*s\n",
            (int)vm_erg.fehler_text.größe, vm_erg.fehler_text.daten != NULL ? vm_erg.fehler_text.daten : "");
        repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer, fbuf);
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    // Nur bei fehlerfreier Ausfuehrung in den dauerhaften Verlauf uebernehmen!
    if (in_verlauf_speichern)
    {
        repl_verlauf_anhängen(repl, getrimmt);
    }

    bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
    erg.erfolgreich = true;
    return erg;
}
