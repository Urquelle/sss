#include "ereignis_prüfungen.h"

#include "spf/backend.h"
#include "spf/comptime.h"
#include "spf/ir.h"
#include "spf/lexer.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/zone.h"

#include <string.h>

Ereignis_Prüfer
ereignis_prüfer(void)
{
    Ereignis_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

void
ereignis_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Ereignis_Prüfer* prüfer,
    BIS_text_t name,
    Ereignis_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
ereignis_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    Ereignis_Prüfer* prüfer,
    FILE* ausgabe)
{
    ereignis_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ereignis Stabile Abo-IDs, Abmelden & NULL-Warnung"), ereignis_prüfer_stabile_ids_abmelden_und_null_warnung_prüfen, ausgabe);
    ereignis_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ereignis Vollständige Pipeline-Abdeckung & Kontext"), ereignis_prüfer_alle_pipeline_phasen_prüfen, ausgabe);
    ereignis_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ereignis Abbruch, Verbraucht & Diagnose-Filter"), ereignis_prüfer_abbruch_verbraucht_und_diagnose_filter_prüfen, ausgabe);
    ereignis_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ereignis Dynamische Quelltext-Einspeisung (Jai-Stil & Fixpunkt)"), ereignis_prüfer_quelltext_einspeisung_jai_stil_prüfen, ausgabe);
    ereignis_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ereignis Thread-Puffer & Deterministische Auslieferung"), ereignis_prüfer_puffer_deterministische_auslieferung_prüfen, ausgabe);
}

static SPF_ereignis_antwort_e
qs_ev_zähler_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    (void)ereignis;
    g32* zähler = (g32*)kontext;
    if (zähler != NULL)
    {
        *zähler += 1;
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

Prüfung_Ergebnis
ereignis_prüfer_stabile_ids_abmelden_und_null_warnung_prüfen(SPF_schöpfer_t* basis_schöpfer, Ereignis_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(64));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    // NULL-Callback muss Warnung ausloesen und Abo-ID 0 liefern
    SPF_ereignis_empfänger_t null_emp = {
        .name = bis_text("kaputt"),
        .EreignisVerarbeiten = NULL,
        .kontext = NULL,
    };
    n32 null_id = spf_ereignis_empfänger_abo(&sp, &schöpfer, &null_emp);
    TEST_ANNAHME_GL_G32(0, null_id, "NULL-Callback darf keine gueltige Abo-ID liefern");
    TEST_ANNAHME(
        spf_diagnostik_hat_meldung(*schöpfer.ereignis_diagnostik, SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG),
        "NULL-Callback muss Ereignis-Warnung diagnostizieren");
    TEST_ANNAHME(
        !spf_diagnostik_hat_fehler(*schöpfer.ereignis_diagnostik),
        "Ereignis-Warnung darf kein schwerer Fehler sein");

    // 3 Empfaenger mit stabilen IDs anmelden
    g32 za = 0, zb = 0, zc = 0;
    SPF_ereignis_empfänger_t ea = { .name = bis_text("A"), .EreignisVerarbeiten = qs_ev_zähler_cb, .kontext = &za };
    SPF_ereignis_empfänger_t eb = { .name = bis_text("B"), .EreignisVerarbeiten = qs_ev_zähler_cb, .kontext = &zb };
    SPF_ereignis_empfänger_t ec = { .name = bis_text("C"), .EreignisVerarbeiten = qs_ev_zähler_cb, .kontext = &zc };

    n32 id_a = spf_ereignis_empfänger_abo(&sp, &schöpfer, &ea);
    n32 id_b = spf_ereignis_empfänger_abo(&sp, &schöpfer, &eb);
    n32 id_c = spf_ereignis_empfänger_abo(&sp, &schöpfer, &ec);

    TEST_ANNAHME(id_a > 0 && id_b > id_a && id_c > id_b, "Abo-IDs muessen stabil und monoton steigend sein");

    // Ersten Empfaenger (A) abmelden -> B und C behalten ihre Original-IDs!
    TEST_ANNAHME(spf_ereignis_empfänger_abmelden(&schöpfer, id_a), "Abmelden von A fehlgeschlagen");
    TEST_ANNAHME(!spf_ereignis_empfänger_abmelden(&schöpfer, id_a), "Doppeltes Abmelden von A muss false liefern");

    spf_schöpfer_lexen_begonnen(&schöpfer, bis_text("test.sss"));
    TEST_ANNAHME_GL_G32(0, za, "Abgemeldeter Empfaenger A darf kein Event erhalten");
    TEST_ANNAHME_GL_G32(1, zb, "Empfaenger B muss Event erhalten");
    TEST_ANNAHME_GL_G32(1, zc, "Empfaenger C muss Event erhalten");

    // B ueber seine urspruengliche stabile ID abmelden (kein Index-Shift!)
    TEST_ANNAHME(spf_ereignis_empfänger_abmelden(&schöpfer, id_b), "Abmelden von B ueber Original-ID fehlgeschlagen");
    spf_schöpfer_lexen_beendet(&schöpfer, bis_text("test.sss"));
    TEST_ANNAHME_GL_G32(1, zb, "Abgemeldeter Empfaenger B darf kein weiteres Event erhalten");
    TEST_ANNAHME_GL_G32(2, zc, "Empfaenger C muss weiter Events erhalten");

    TEST_ANNAHME(spf_ereignis_empfänger_abmelden(&schöpfer, id_c), "Abmelden von C fehlgeschlagen");
    TEST_ANNAHME(!spf_ereignis_empfänger_abmelden(&schöpfer, 0), "ID 0 abmelden muss false liefern");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

typedef struct QS_Pipeline_Protokoll_t
{
    g32 lex_beginn;
    g32 lex_ende;
    g32 glieder;
    g32 syn_beginn;
    g32 syn_ende;
    g32 knoten;
    g32 sem_beginn;
    g32 sem_ende;
    g32 ct_beginn;
    g32 ct_ende;
    g32 ir_beginn;
    g32 ir_ende;
    g32 opt_beginn;
    g32 opt_ende;
    g32 ausf_beginn;
    g32 ausf_ende;
    w32 asb_gesehen;
    w32 sem_gesehen;
    w32 ir_gesehen;
    g64 ausf_ergebnis;
    n64 letzter_zeitstempel;
    w32 monoton;
} QS_Pipeline_Protokoll_t;

static SPF_ereignis_antwort_e
qs_ev_pipeline_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ev, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    QS_Pipeline_Protokoll_t* p = (QS_Pipeline_Protokoll_t*)kontext;
    if (p == NULL || ev == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    if (ev->zeitstempel_ns < p->letzter_zeitstempel)
    {
        p->monoton = false;
    }
    p->letzter_zeitstempel = ev->zeitstempel_ns;

    switch (ev->art)
    {
        case SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN:      p->lex_beginn += 1; break;
        case SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET:       p->lex_ende += 1; break;
        case SPF_EREIGNIS_ART_GLIED_ERSTELLT:            p->glieder += 1; break;
        case SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN:   p->syn_beginn += 1; break;
        case SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET:
            p->syn_ende += 1;
            if (ev->syntax.asb != NULL) p->asb_gesehen = true;
            break;
        case SPF_EREIGNIS_ART_SYNTAX_KNOTEN_ERSTELLT:    p->knoten += 1; break;
        case SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN: p->sem_beginn += 1; break;
        case SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET:
            p->sem_ende += 1;
            if (ev->semantik.semantik != NULL) p->sem_gesehen = true;
            break;
        case SPF_EREIGNIS_ART_COMPTIME_BEGONNEN:         p->ct_beginn += 1; break;
        case SPF_EREIGNIS_ART_COMPTIME_BEENDET:          p->ct_ende += 1; break;
        case SPF_EREIGNIS_ART_IR_GENERIERUNG_BEGONNEN:   p->ir_beginn += 1; break;
        case SPF_EREIGNIS_ART_IR_GENERIERUNG_BEENDET:
            p->ir_ende += 1;
            if (ev->ir.modul != NULL) p->ir_gesehen = true;
            break;
        case SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEGONNEN:   p->opt_beginn += 1; break;
        case SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEENDET:    p->opt_ende += 1; break;
        case SPF_EREIGNIS_ART_AUSFÜHRUNG_BEGONNEN:       p->ausf_beginn += 1; break;
        case SPF_EREIGNIS_ART_AUSFÜHRUNG_BEENDET:
            p->ausf_ende += 1;
            p->ausf_ergebnis = ev->ausführung.rückgabe_ganz;
            break;
        default: break;
    }

    return SPF_EREIGNIS_ANTWORT_WEITER;
}

Prüfung_Ergebnis
ereignis_prüfer_alle_pipeline_phasen_prüfen(SPF_schöpfer_t* basis_schöpfer, Ereignis_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t ps = bis_speicher_scratch_erstellen(KB(256));
    BIS_speicher_t fs = bis_speicher_scratch_erstellen(KB(128));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&ps, &fs, bis_bs());

    QS_Pipeline_Protokoll_t prot = {0};
    prot.monoton = true;
    SPF_ereignis_empfänger_t emp = {
        .name = bis_text("pipeline_protokoll"),
        .EreignisVerarbeiten = qs_ev_pipeline_cb,
        .kontext = &prot,
    };
    spf_ereignis_empfänger_abo(&ps, &schöpfer, &emp);

    BIS_text_t datei = bis_text("pipeline.sss");
    BIS_text_t quelltext = bis_text(
        "Verdopple || (n | G32) -> G32 { ergo n * 2. }\n"
        "Ausführen || () -> G32 { k | G32 = #! Verdopple(21). ergo k. }\n");

    SPF_lexer_t* lexer = spf_lexer(&ps, datei, quelltext);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

    SPF_syntax_t* syntax = spf_syntax(&schöpfer, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);

    SEM_zone_t* system = spf_sem_zone(&ps, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&ps, bis_text("global"), system);
    sem_system_zone_init(&ps, system);
    SEM_t* sem = sem_neu(&ps, asb, system, global);
    sem_starten(&schöpfer, sem, true);

    SPF_comptime_optionen_t ct_opt = { .max_schritte = 10000, .ausgabe = NULL, .ausgabe_puffer = NULL };
    TEST_ANNAHME(spf_comptime_ausführen(&ps, &schöpfer, asb, sem, ct_opt), "Comptime fehlgeschlagen");

    SPF_senker_t* senker = spf_senker_erstellen(&ps);
    spf_senker_init(&ps, senker, &schöpfer, asb, sem);
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);

    spf_schöpfer_ir_optimierung_begonnen(&schöpfer, datei, modul, bis_text("dce"), sem->diagnostik);
    spf_schöpfer_ir_optimierung_beendet(&schöpfer, datei, modul, bis_text("dce"), sem->diagnostik);

    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(&ps, modul, sem->diagnostik);
    TEST_ANNAHME_IST_NICHT_NULL(artefakt, "VM-Uebersetzung fehlgeschlagen");

    spf_schöpfer_ausführung_begonnen(&schöpfer, datei, bis_text("Ausführen"));
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = vm.Ausführen(&ps, artefakt, bis_text("Ausführen"), opt);
    spf_schöpfer_ausführung_beendet(&schöpfer, datei, bis_text("Ausführen"), erg.erfolgreich, erg.rückgabe_ganz);

    TEST_ANNAHME(erg.erfolgreich, "VM-Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, prot.lex_beginn, "LEX_ANALYSE_BEGONNEN fehlt");
    TEST_ANNAHME_GL_G32(1, prot.lex_ende, "LEX_ANALYSE_BEENDET fehlt");
    TEST_ANNAHME(prot.glieder > 10, "GLIED_ERSTELLT muss fuer jedes Glied feuern");
    TEST_ANNAHME_GL_G32(1, prot.syn_beginn, "SYNTAX_ANALYSE_BEGONNEN fehlt");
    TEST_ANNAHME_GL_G32(1, prot.syn_ende, "SYNTAX_ANALYSE_BEENDET fehlt");
    TEST_ANNAHME(prot.knoten > 0, "SYNTAX_KNOTEN_ERSTELLT fehlt");
    TEST_ANNAHME_GL_G32(1, prot.sem_beginn, "SEMANTIK_ANALYSE_BEGONNEN fehlt");
    TEST_ANNAHME_GL_G32(1, prot.sem_ende, "SEMANTIK_ANALYSE_BEENDET fehlt");
    TEST_ANNAHME_GL_G32(1, prot.ct_beginn, "COMPTIME_BEGONNEN fehlt");
    TEST_ANNAHME_GL_G32(1, prot.ct_ende, "COMPTIME_BEENDET fehlt");
    TEST_ANNAHME(prot.ir_beginn >= 1 && prot.ir_ende >= 1, "IR_GENERIERUNG Events fehlen");
    TEST_ANNAHME_GL_G32(1, prot.opt_beginn, "IR_OPTIMIERUNG_BEGONNEN fehlt");
    TEST_ANNAHME_GL_G32(1, prot.opt_ende, "IR_OPTIMIERUNG_BEENDET fehlt");
    TEST_ANNAHME_GL_G32(1, prot.ausf_beginn, "AUSFUEHRUNG_BEGONNEN fehlt");
    TEST_ANNAHME_GL_G32(1, prot.ausf_ende, "AUSFUEHRUNG_BEENDET fehlt");
    TEST_ANNAHME(prot.asb_gesehen && prot.sem_gesehen && prot.ir_gesehen, "Phasen-Nutzdaten (ASB/Semantik/IR) muessen gefuellt sein");
    TEST_ANNAHME_GL_G32(42, prot.ausf_ergebnis, "Ausfuehrung-Event muss Rueckgabewert 42 enthalten");
    TEST_ANNAHME(prot.monoton && prot.letzter_zeitstempel > 0, "Event-Zeitstempel muessen monoton > 0 sein");

    bis_speicher_scratch_zerstören(&fs);
    bis_speicher_scratch_zerstören(&ps);
    return prüfung_ergebnis_erfolg();
}

static SPF_ereignis_antwort_e
qs_ev_diagnose_filter_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ev, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    g32* unterdrückt = (g32*)kontext;
    if (ev != NULL && ev->art == SPF_EREIGNIS_ART_DIAGNOSE_GEMELDET &&
        ev->diagnose.meldung != NULL && ev->diagnose.meldung->fehler != NULL &&
        ev->diagnose.meldung->fehler->kennung == SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG)
    {
        if (unterdrückt != NULL)
        {
            *unterdrückt += 1;
        }
        return SPF_EREIGNIS_ANTWORT_VERBRAUCHT;
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

static SPF_ereignis_antwort_e
qs_ev_abbruch_nach_3_gliedern_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ev, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    g32* z = (g32*)kontext;
    if (ev != NULL && ev->art == SPF_EREIGNIS_ART_GLIED_ERSTELLT && z != NULL)
    {
        *z += 1;
        if (*z >= 3)
        {
            return SPF_EREIGNIS_ANTWORT_ABBRECHEN;
        }
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

Prüfung_Ergebnis
ereignis_prüfer_abbruch_verbraucht_und_diagnose_filter_prüfen(SPF_schöpfer_t* basis_schöpfer, Ereignis_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(64));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    // 1. Diagnose-Filterung via VERBRAUCHT
    g32 unterdrückt = 0;
    SPF_ereignis_empfänger_t filter_emp = {
        .name = bis_text("diag_filter"),
        .EreignisVerarbeiten = qs_ev_diagnose_filter_cb,
        .kontext = &unterdrückt,
    };
    n32 fid = spf_ereignis_empfänger_abo(&sp, &schöpfer, &filter_emp);

    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_meldung_t* m_warn = spf_meldung(&sp, spf_spanne(),
        spf_fehler_mit_schwere(&sp, bis_text("gefilterte warnung"), SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG, SPF_DIAGNOSTIK_SCHWERE_WARNUNG));
    SPF_meldung_t* m_err = spf_meldung(&sp, spf_spanne(),
        spf_fehler(&sp, bis_text("echter fehler"), SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK));

    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ANTWORT_VERBRAUCHT, spf_schöpfer_diagnose_melden(&schöpfer, diag, m_warn), "Warnung muss als VERBRAUCHT gemeldet werden");
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ANTWORT_WEITER, spf_schöpfer_diagnose_melden(&schöpfer, diag, m_err), "Fehler muss durchgelassen werden");
    TEST_ANNAHME_GL_G32(1, unterdrückt, "Genau 1 Diagnose muss unterdrueckt worden sein");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(diag->meldungen), "Nur der nicht-gefilterte Fehler darf in diag landen");

    spf_ereignis_empfänger_abmelden(&schöpfer, fid);

    // 2. Kooperativer Abbruch mitten im Lexen
    g32 glied_zähler = 0;
    SPF_ereignis_empfänger_t abbruch_emp = {
        .name = bis_text("abbruch"),
        .EreignisVerarbeiten = qs_ev_abbruch_nach_3_gliedern_cb,
        .kontext = &glied_zähler,
    };
    spf_ereignis_empfänger_abo(&sp, &schöpfer, &abbruch_emp);

    SPF_lexer_t* lex = spf_lexer(&sp, bis_text("lang.sss"), bis_text("a | G32 = 1 + 2 + 3 + 4 + 5 + 6."));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lex, 0);

    TEST_ANNAHME(spf_schöpfer_ist_abgebrochen(&schöpfer), "Atomares Abbruch-Flag muss gesetzt sein");
    TEST_ANNAHME_GL_G32(3, glied_zähler, "Hook muss genau nach 3 Gliedern abgebrochen haben");
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(glieder), "Lexer muss nach Abbruch sofort stoppen");

    spf_schöpfer_abbruch_zurücksetzen(&schöpfer);
    TEST_ANNAHME(!spf_schöpfer_ist_abgebrochen(&schöpfer), "Abbruch-Flag muss zuruecksetzbar sein");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

typedef struct QS_Jai_Einspeisung_Kontext_t
{
    w32 runde1_ausgelöst;
    w32 runde2_ausgelöst;
    g32 einspeisung_events;
} QS_Jai_Einspeisung_Kontext_t;

static SPF_ereignis_antwort_e
qs_ev_jai_einspeisung_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ev, void* kontext)
{
    (void)speicher;
    QS_Jai_Einspeisung_Kontext_t* k = (QS_Jai_Einspeisung_Kontext_t*)kontext;
    if (k == NULL || ev == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    if (ev->art == SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET && !k->runde1_ausgelöst)
    {
        k->runde1_ausgelöst = true;
        // Runde 1: Hilfsroutine einspeisen (wie Jai add_build_string)
        spf_schöpfer_quelltext_einspeisen(
            schöpfer,
            bis_text(""),
            bis_text("GeneriertBasis || () -> G32 { ergo 2. }\n"));
    }
    else if (ev->art == SPF_EREIGNIS_ART_QUELLTEXT_EINGESPEIST)
    {
        k->einspeisung_events += 1;
        if (!k->runde2_ausgelöst)
        {
            k->runde2_ausgelöst = true;
            // Runde 2 (Fixpunkt!): Routine einspeisen, die auf Runde 1 aufbaut
            spf_schöpfer_quelltext_einspeisen(
                schöpfer,
                bis_text("generiert_doppelt.sss"),
                bis_text("GeneriertDoppelt || (x | G32) -> G32 { ergo x * GeneriertBasis(). }\n"));
        }
    }

    return SPF_EREIGNIS_ANTWORT_WEITER;
}

static SPF_ereignis_antwort_e
qs_ev_endlos_einspeisung_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ev, void* kontext)
{
    (void)speicher;
    (void)kontext;
    if (ev != NULL && ev->art == SPF_EREIGNIS_ART_QUELLTEXT_EINGESPEIST)
    {
        spf_schöpfer_quelltext_einspeisen(schöpfer, bis_text(""), bis_text("x_tmp | G32 = 1.\n"));
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

Prüfung_Ergebnis
ereignis_prüfer_quelltext_einspeisung_jai_stil_prüfen(SPF_schöpfer_t* basis_schöpfer, Ereignis_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t ps = bis_speicher_scratch_erstellen(KB(256));
    BIS_speicher_t fs = bis_speicher_scratch_erstellen(KB(128));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&ps, &fs, bis_bs());

    QS_Jai_Einspeisung_Kontext_t ktx = {0};
    SPF_ereignis_empfänger_t emp = {
        .name = bis_text("jai_codegen"),
        .EreignisVerarbeiten = qs_ev_jai_einspeisung_cb,
        .kontext = &ktx,
    };
    spf_ereignis_empfänger_abo(&ps, &schöpfer, &emp);

    // Hauptprogramm ruft `GeneriertDoppelt(21)` auf, das erst dynamisch ueber 2 Runden erzeugt wird!
    BIS_text_t quelltext = bis_text("Ausführen || () -> G32 { ergo GeneriertDoppelt(21). }\n");
    SPF_lexer_t* lexer = spf_lexer(&ps, bis_text("haupt.sss"), quelltext);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);

    SPF_syntax_t* syntax = spf_syntax(&schöpfer, bis_text("haupt.sss"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    TEST_ANNAHME(!spf_diagnostik_hat_fehler(syntax->diagnostik), "Syntax nach Einspeisung darf keine Fehler haben");
    TEST_ANNAHME_GL_G32(2, ktx.einspeisung_events, "Fixpunkt-Schleife muss beide eingespeisten Quellen verarbeitet haben");

    SEM_zone_t* system = spf_sem_zone(&ps, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&ps, bis_text("global"), system);
    sem_system_zone_init(&ps, system);
    SEM_t* sem = sem_neu(&ps, asb, system, global);
    sem_starten(&schöpfer, sem, true);
    TEST_ANNAHME(!spf_diagnostik_hat_fehler(*sem->diagnostik), "Semantik muss eingespeiste Routinen aufloesen");

    SPF_senker_t* senker = spf_senker_erstellen(&ps);
    spf_senker_init(&ps, senker, &schöpfer, asb, sem);
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);

    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(&ps, modul, sem->diagnostik);
    TEST_ANNAHME_IST_NICHT_NULL(artefakt, "VM-Uebersetzung nach Einspeisung fehlgeschlagen");

    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = vm.Ausführen(&ps, artefakt, bis_text("Ausführen"), opt);
    TEST_ANNAHME(erg.erfolgreich, "Ausfuehrung eingespeister Routinen fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, erg.rückgabe_ganz, "GeneriertDoppelt(21) muss 42 liefern");

    // Endlos-Einspeisungs-Schutzlimit (64 Runden) pruefen
    BIS_speicher_t ps2 = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t s2 = spf_schöpfer(&ps2, &ps2, bis_bs());
    SPF_ereignis_empfänger_t endlos = {
        .name = bis_text("endlos"),
        .EreignisVerarbeiten = qs_ev_endlos_einspeisung_cb,
        .kontext = NULL,
    };
    spf_ereignis_empfänger_abo(&ps2, &s2, &endlos);
    spf_schöpfer_quelltext_einspeisen(&s2, bis_text(""), bis_text("a0 | G32 = 0.\n"));

    SYN_asb_t* leer_asb = (SYN_asb_t*)ps2.Anfordern(&ps2, (g64)sizeof(SYN_asb_t));
    leer_asb->dateiname = bis_text("leer.sss");
    leer_asb->anweisungen = bis_feld_zgr(&ps2, sizeof(SYN_knoten_t));
    SPF_diagnostik_t* diag2 = spf_diagnostik(&ps2);

    TEST_ANNAHME(!spf_schöpfer_eingespeiste_quelltexte_verarbeiten(&s2, leer_asb, diag2), "Endlos-Einspeisung muss nach 64 Runden abbrechen");
    TEST_ANNAHME(spf_diagnostik_hat_meldung(*diag2, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT), "Endlos-Einspeisung muss Diagnose melden");

    bis_speicher_scratch_zerstören(&ps2);
    bis_speicher_scratch_zerstören(&fs);
    bis_speicher_scratch_zerstören(&ps);
    return prüfung_ergebnis_erfolg();
}

typedef struct QS_Puffer_Protokoll_t
{
    n32 arten[8];
    g32 anzahl;
    g32 abbrechen_bei;
} QS_Puffer_Protokoll_t;

static SPF_ereignis_antwort_e
qs_ev_puffer_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ev, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    QS_Puffer_Protokoll_t* p = (QS_Puffer_Protokoll_t*)kontext;
    if (p != NULL && ev != NULL && p->anzahl < 8)
    {
        p->arten[p->anzahl] = ev->art;
        p->anzahl += 1;
        if (p->abbrechen_bei > 0 && p->anzahl >= p->abbrechen_bei)
        {
            return SPF_EREIGNIS_ANTWORT_ABBRECHEN;
        }
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

Prüfung_Ergebnis
ereignis_prüfer_puffer_deterministische_auslieferung_prüfen(SPF_schöpfer_t* basis_schöpfer, Ereignis_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(64));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    // Simuliert zwei Worker-Puffer (Datei A, Datei B)
    SPF_ereignis_puffer_t puffer_a = {0};
    SPF_ereignis_puffer_t puffer_b = {0};
    spf_ereignis_puffer_init(&puffer_a);
    spf_ereignis_puffer_init(&puffer_b);

    SPF_ereignis_t e1 = { .art = SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN, .quelle = bis_text("a.sss") };
    SPF_ereignis_t e2 = { .art = SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET, .quelle = bis_text("a.sss") };
    SPF_ereignis_t e3 = { .art = SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN, .quelle = bis_text("b.sss") };
    SPF_ereignis_t e4 = { .art = SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET, .quelle = bis_text("b.sss") };

    spf_ereignis_puffer_hinzufügen(&sp, &puffer_a, e1);
    spf_ereignis_puffer_hinzufügen(&sp, &puffer_a, e2);
    spf_ereignis_puffer_hinzufügen(&sp, &puffer_b, e3);
    spf_ereignis_puffer_hinzufügen(&sp, &puffer_b, e4);

    QS_Puffer_Protokoll_t prot = {0};
    SPF_ereignis_empfänger_t emp = {
        .name = bis_text("puffer_emp"),
        .EreignisVerarbeiten = qs_ev_puffer_cb,
        .kontext = &prot,
    };
    spf_ereignis_empfänger_abo(&sp, &schöpfer, &emp);

    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ANTWORT_WEITER, spf_ereignis_puffer_ausliefern(&schöpfer, &puffer_a), "Puffer A Auslieferung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ANTWORT_WEITER, spf_ereignis_puffer_ausliefern(&schöpfer, &puffer_b), "Puffer B Auslieferung fehlgeschlagen");

    TEST_ANNAHME_GL_G32(4, prot.anzahl, "Alle 4 gepufferten Events muessen ausgeliefert worden sein");
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN, prot.arten[0], "Reihenfolge [0] stimmt nicht");
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET, prot.arten[1], "Reihenfolge [1] stimmt nicht");
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN, prot.arten[2], "Reihenfolge [2] stimmt nicht");
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET, prot.arten[3], "Reihenfolge [3] stimmt nicht");

    // Abbruch waehrend Puffer-Auslieferung pruefen
    prot.anzahl = 0;
    prot.abbrechen_bei = 1;
    TEST_ANNAHME_GL_G32(SPF_EREIGNIS_ANTWORT_ABBRECHEN, spf_ereignis_puffer_ausliefern(&schöpfer, &puffer_a), "Abbruch muss sofort gestoppt werden");
    TEST_ANNAHME_GL_G32(1, prot.anzahl, "Nach Abbruch duerfen keine weiteren gepufferten Events ausgeliefert werden");

    spf_ereignis_puffer_leeren(&puffer_a);
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&puffer_a.ereignisse), "Geleerter Puffer muss 0 Elemente haben");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
