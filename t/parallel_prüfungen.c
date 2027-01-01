#include "parallel_prüfungen.h"

#include "spf/opt.h"
#include "spf/senker.h"
#include "spf/vm.h"

#include <stdio.h>
#include <string.h>

Parallel_Prüfer
parallel_prüfer(void)
{
    Parallel_Prüfer erg = {0};
    return erg;
}

void
parallel_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Parallel_Prüfer* prüfer,
    BIS_text_t name,
    Parallel_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
parallel_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    Parallel_Prüfer* prüfer,
    FILE* ausgabe)
{
    parallel_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("OS-Threading, Sperren, RW-Lock & Worker-Pool"),
        parallel_prüfer_bs_threading_und_pool_prüfen, ausgabe);
    parallel_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("Stufe 1: Paralleles Multi-Datei-Parsen & Determinismus"),
        parallel_prüfer_stufe1_multi_datei_determinismus_prüfen, ausgabe);
    parallel_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("Stufe 2: Parallele Routine-IR-Optimierung & Parität (1 vs 4 Fäden)"),
        parallel_prüfer_stufe2_ir_opt_determinismus_prüfen, ausgabe);
    parallel_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("Minimaler UTF-8 JSON-Parser & -Schreiber (inkl. Surrogates & Tiefenschutz)"),
        parallel_prüfer_json_parser_und_schreiber_prüfen, ausgabe);
}

typedef struct QS_pool_test_ctx_t
{
    g64* ergebnisse;
    BIS_sperre_t zähler_sperre;
    BIS_rw_sperre_t rw_sperre;
    BIS_speicher_t* sperre_speicher;
    g64 summe;
} QS_pool_test_ctx_t;

static void
qs_pool_test_aufgabe(g32 idx, g32 arbeiter, void* kontext)
{
    (void)arbeiter;
    QS_pool_test_ctx_t* ctx = (QS_pool_test_ctx_t*)kontext;

    // Parallel in geteilte gesperrte Arena allokieren
    g64* zelle = (g64*)ctx->sperre_speicher->Anfordern(ctx->sperre_speicher, (g64)sizeof(g64));
    *zelle = (g64)(idx + 1) * (g64)(idx + 1);
    ctx->ergebnisse[idx] = *zelle;

    bis_bs_rw_sperre_lesen_sperren(&ctx->rw_sperre);
    g64 v = *zelle;
    bis_bs_rw_sperre_lesen_entsperren(&ctx->rw_sperre);

    bis_bs_sperre_sperren(&ctx->zähler_sperre);
    ctx->summe += v;
    bis_bs_sperre_entsperren(&ctx->zähler_sperre);
}

Prüfung_Ergebnis
parallel_prüfer_bs_threading_und_pool_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    TEST_ANNAHME(bis_bs_cpu_kerne() >= 1, "Mindestens 1 CPU-Kern erwartet");

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_pool_t* pool = bis_pool_erstellen(&sp);
    TEST_ANNAHME_IST_NICHT_NULL(pool, "Pool-Allokation fehlgeschlagen");
    TEST_ANNAHME(bis_pool_init(&sp, pool, 4), "Pool-Initialisierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(4, bis_pool_fäden_anzahl(pool), "Pool muss 4 Arbeiter-Fäden haben");

    g64 werte[64] = {0};
    BIS_sperre_speicher_t hülle;
    bis_sperre_speicher_init(&hülle, &sp);

    QS_pool_test_ctx_t ctx = {
        .ergebnisse = werte,
        .sperre_speicher = &hülle.speicher,
        .summe = 0,
    };
    bis_bs_sperre_init(&ctx.zähler_sperre);
    bis_bs_rw_sperre_init(&ctx.rw_sperre);

    bis_pool_parallel_für(pool, 64, qs_pool_test_aufgabe, &ctx);

    // Zweite Runde auf demselben Pool prüft saubere Barrieren-Wiederverwendung
    bis_bs_rw_sperre_schreiben_sperren(&ctx.rw_sperre);
    ctx.summe = 0;
    bis_bs_rw_sperre_schreiben_entsperren(&ctx.rw_sperre);

    bis_pool_parallel_für(pool, 64, qs_pool_test_aufgabe, &ctx);

    g64 erwartet_summe = 0;
    for (g32 i = 0; i < 64; ++i)
    {
        g64 erwartet = (g64)(i + 1) * (g64)(i + 1);
        TEST_ANNAHME_GL_G32(erwartet, werte[i], "Paralleles Aufgabenergebnis stimmt nicht");
        erwartet_summe += erwartet;
    }
    TEST_ANNAHME_GL_G32(erwartet_summe, ctx.summe, "Gesamtsumme über Sperre muss exakt stimmen");

    bis_bs_rw_sperre_zerstören(&ctx.rw_sperre);
    bis_bs_sperre_zerstören(&ctx.zähler_sperre);
    bis_sperre_speicher_zerstören(&hülle);
    bis_pool_zerstören(pool);
    bis_speicher_arena_zerstören(&sp);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
parallel_prüfer_stufe1_multi_datei_determinismus_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer)
{
    (void)prüfer;

    SPF_datei_eingabe_t eingaben[6] = {
        { bis_text("a_gültig.sss"), bis_text("A || () -> G32 { ergo 10. }"), true },
        { bis_text("b_fehler.sss"), bis_text("B || () -> G32 { x | G32 = ; ergo 1. }"), true },
        { bis_text("c_umlaut.sss"), bis_text("Größe || (länge | G32) -> G32 { ergo länge * 2. }"), true },
        { bis_text("d_fehler.sss"), bis_text("D || ( { }"), true },
        { bis_text("e_emoji.sss"),  bis_text("🚀 || () -> G32 { ergo 42. }"), true },
        { bis_text("f_gültig.sss"), bis_text("Punkt || schablone { x | G32. y | G32. }"), true },
    };

    BIS_speicher_t sp1 = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t sp4 = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t s1 = spf_schöpfer(&sp1, &sp1, schöpfer->bs);
    SPF_schöpfer_t s4 = spf_schöpfer(&sp4, &sp4, schöpfer->bs);

    BIS_pool_t* pool1 = bis_pool_erstellen(&sp1);
    bis_pool_init(&sp1, pool1, 1);
    BIS_pool_t* pool4 = bis_pool_erstellen(&sp4);
    bis_pool_init(&sp4, pool4, 4);

    SPF_datei_ergebnis_t erg1[6] = {0};
    SPF_datei_ergebnis_t erg4[6] = {0};
    SPF_diagnostik_t* diag1 = spf_diagnostik(&sp1);
    SPF_diagnostik_t* diag4 = spf_diagnostik(&sp4);

    w32 ok1 = spf_parallel_dateien_parsen(&sp1, &s1, pool1, eingaben, 6, erg1, diag1);
    w32 ok4 = spf_parallel_dateien_parsen(&sp4, &s4, pool4, eingaben, 6, erg4, diag4);

    TEST_ANNAHME_GL_G32(false, ok1, "Eingaben mit Syntaxfehlern müssen ok=false liefern");
    TEST_ANNAHME_GL_G32(ok1, ok4, "Paralleler Lauf muss dasselbe Gesamtergebnis liefern");

    g32 m_anz1 = bis_feld_anzahl(diag1->meldungen);
    g32 m_anz4 = bis_feld_anzahl(diag4->meldungen);
    TEST_ANNAHME(m_anz1 > 0, "Mindestens eine Syntaxdiagnose erwartet");
    TEST_ANNAHME_GL_G32(m_anz1, m_anz4, "Diagnoseanzahl muss zwischen 1 und 4 Fäden identisch sein");

    for (g32 i = 0; i < m_anz1; ++i)
    {
        SPF_meldung_t* a = (SPF_meldung_t*)bis_feld_zgr_element(diag1->meldungen, i);
        SPF_meldung_t* b = (SPF_meldung_t*)bis_feld_zgr_element(diag4->meldungen, i);
        TEST_ANNAHME_GL_G32(a->fehler->kennung, b->fehler->kennung, "Diagnose-Kennung muss deterministisch sortiert sein");
        TEST_ANNAHME_GL_G32(a->spanne.von.versatz, b->spanne.von.versatz, "Diagnose-Versatz muss deterministisch identisch sein");
        TEST_ANNAHME(
            bis_text_ist_gleich(spf_stelle_datei(&a->spanne.von), spf_stelle_datei(&b->spanne.von)),
            "Diagnose-Quelldatei muss deterministisch sortiert sein");
    }

    // Gültige Dateien müssen valide ASBs haben
    TEST_ANNAHME(erg4[0].erfolgreich && erg4[0].asb != NULL, "Datei 0 muss erfolgreich geparst sein");
    TEST_ANNAHME(erg4[2].erfolgreich && erg4[2].asb != NULL, "Datei 2 (Umlaute) muss erfolgreich geparst sein");
    TEST_ANNAHME(erg4[4].erfolgreich && erg4[4].asb != NULL, "Datei 4 (Emoji) muss erfolgreich geparst sein");
    TEST_ANNAHME(erg4[5].erfolgreich && erg4[5].asb != NULL, "Datei 5 muss erfolgreich geparst sein");

    spf_parallel_datei_ergebnisse_freigeben(erg1, 6);
    spf_parallel_datei_ergebnisse_freigeben(erg4, 6);
    bis_pool_zerstören(pool1);
    bis_pool_zerstören(pool4);
    bis_speicher_arena_zerstören(&sp1);
    bis_speicher_arena_zerstören(&sp4);

    return prüfung_ergebnis_erfolg();
}

static w32
qs_opt_mit_fäden_ausführen(
    BIS_betriebssystem_t bs,
    BIS_text_t quelltext,
    g32 fäden,
    SPF_opt_statistik_t* stat_erg,
    g64* ergebnis_wert)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t s = spf_schöpfer(&sp, &sp, bs);
    BIS_pool_t* pool = bis_pool_erstellen(&sp);
    bis_pool_init(&sp, pool, fäden);
    spf_schöpfer_pool_setzen(&s, pool);

    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_lexer_t* lex = spf_lexer(&sp, bis_text("parallel_opt.sss"), quelltext);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&s, lex, 0);
    SPF_syntax_t* syn = spf_syntax(&s, bis_text("parallel_opt.sss"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);

    SEM_zone_t* sys = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* glob = spf_sem_zone(&sp, bis_text("global"), sys);
    sem_system_zone_init(&sp, sys);
    SEM_t* sem = sem_neu(&sp, asb, sys, glob);
    sem_starten(&s, sem, true);

    SPF_senker_t* senker = spf_senker_erstellen(&sp);
    spf_senker_init(&sp, senker, &s, asb, sem);
    senker->sicherheits_modus = SPF_SICHERHEIT_RELEASE_SCHNELL;
    SPF_ir_modul_t* ir = spf_senker_ausführen(senker);

    w32 ok = ir != NULL && spf_opt_modul_ausführen(&sp, &s, ir, SPF_OPT_STUFE_O2, diag, stat_erg);
    if (ok)
    {
        SPF_backend_t backend = spf_vm_backend();
        void* artefakt = backend.Übersetzen(&sp, ir, diag);
        if (artefakt == NULL)
        {
            ok = false;
        }
        else
        {
            SPF_backend_optionen_t opt = { .max_schritte = 100000, .speicher_größe = 0, .ausgabe = NULL, .ausgabe_puffer = NULL };
            SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, artefakt, bis_text("Ausführen"), opt);
            ok = erg.erfolgreich;
            if (ergebnis_wert != NULL) *ergebnis_wert = erg.rückgabe_ganz;
        }
    }

    bis_pool_zerstören(pool);
    bis_speicher_arena_zerstören(&sp);
    return ok;
}

Prüfung_Ergebnis
parallel_prüfer_stufe2_ir_opt_determinismus_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer)
{
    (void)prüfer;

    BIS_text_t quelltext = bis_text(
        "Hilf1 || (x | G32) -> G32 { t | G32 = 2 + 3. tot | G32 = 99 * 99. ergo x + t. }\n"
        "Hilf2 || (n | G32) -> G32 {\n"
        "    s | G32 = 0.\n"
        "    für i | 0..=n { s += i. }\n"
        "    ergo s.\n"
        "}\n"
        "Hilf3 || (a | G32; b | G32) -> G32 {\n"
        "    wenn 1 < 2 { ergo a * 2 + b. } sonst { ergo 0. }\n"
        "}\n"
        "Hilf4 || (x | G32) -> G32 { k | G32 = x + 0. ergo k * 1. }\n"
        "Hilf5 || (x | G32) -> G32 { ergo Hilf1(x) + Hilf4(x). }\n"
        "Ausführen || () -> G32 {\n"
        "    r1 | G32 = Hilf2(10).\n"
        "    r2 | G32 = Hilf3(5; 7).\n"
        "    r3 | G32 = Hilf5(4).\n"
        "    ergo r1 + r2 + r3.\n"
        "}\n");

    SPF_opt_statistik_t stat1 = {0}, stat4 = {0};
    g64 wert1 = 0, wert4 = 0;

    TEST_ANNAHME(
        qs_opt_mit_fäden_ausführen(schöpfer->bs, quelltext, 1, &stat1, &wert1),
        "Sequentielle IR-Optimierung fehlgeschlagen");
    TEST_ANNAHME(
        qs_opt_mit_fäden_ausführen(schöpfer->bs, quelltext, 4, &stat4, &wert4),
        "Parallele IR-Optimierung (4 Fäden) fehlgeschlagen");

    // 0..10 inklusiv = 55; 55 + 17 + ((4+5) + 4) = 55 + 17 + 13 = 85
    TEST_ANNAHME_GL_G32(85, wert1, "Ausführungsergebnis (1 Faden) falsch");
    TEST_ANNAHME_GL_G32(wert1, wert4, "Ausführungsergebnis muss bei 4 Fäden bit-identisch sein");
    TEST_ANNAHME_GL_G32(stat1.mem2reg_variablen, stat4.mem2reg_variablen, "Mem2Reg-Statistik muss deterministisch sein");
    TEST_ANNAHME_GL_G32(stat1.konstanten_gefaltet, stat4.konstanten_gefaltet, "Constant-Folding-Statistik muss deterministisch sein");
    TEST_ANNAHME_GL_G32(stat1.tote_anweisungen_entfernt, stat4.tote_anweisungen_entfernt, "DCE-Statistik muss deterministisch sein");
    TEST_ANNAHME_GL_G32(stat1.aufrufe_eingebettet, stat4.aufrufe_eingebettet, "Inlining-Statistik muss deterministisch sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
parallel_prüfer_json_parser_und_schreiber_prüfen(SPF_schöpfer_t* schöpfer, Parallel_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    // 1. Gültiges UTF-8 JSON inkl. Umlaute, Escapes & Emoji-Surrogate-Paar
    BIS_text_t eingabe = bis_text(
        "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"textDocument/hover\","
        "\"params\":{\"text\":\"Größe \\\"\\u00fc\\\" \\uD83D\\uDE80\\nZeile2\","
        "\"liste\":[true,false,null,-42,3.5]}}");

    w32 ok = false;
    BIS_json_wert_t* w = bis_json_parsen(&sp, eingabe, &ok);
    TEST_ANNAHME(ok && w != NULL, "Gültiges JSON muss geparst werden");
    TEST_ANNAHME_GL_G32(7, bis_json_ganz_wert(bis_json_objekt_feld(w, "id"), 0), "JSON-ID falsch");

    BIS_json_wert_t* params = bis_json_objekt_feld(w, "params");
    BIS_text_t txt = bis_json_text_wert(bis_json_objekt_feld(params, "text"));
    TEST_ANNAHME(
        bis_text_ist_gleich(txt, bis_text("Größe \"ü\" 🚀\nZeile2")),
        "UTF-8/Unicode-Surrogate-Dekodierung im JSON-Parser fehlgeschlagen");

    BIS_json_wert_t* liste = bis_json_objekt_feld(params, "liste");
    TEST_ANNAHME_GL_G32(5, bis_json_feld_anzahl(liste), "Feldlänge falsch");
    TEST_ANNAHME_GL_G32(true, bis_json_bool_wert(bis_json_feld_element(liste, 0), false), "Element 0 muss true sein");
    TEST_ANNAHME_GL_G32(false, bis_json_bool_wert(bis_json_feld_element(liste, 1), true), "Element 1 muss false sein");
    TEST_ANNAHME_GL_G32(BIS_JSON_NULL, bis_json_feld_element(liste, 2)->art, "Element 2 muss null sein");
    TEST_ANNAHME_GL_G32(-42, bis_json_ganz_wert(bis_json_feld_element(liste, 3), 0), "Element 3 muss -42 sein");

    // Zu groß für G64: ein festgelegter Wert statt undefiniertem Verhalten (sss-ched)
    w32 groß_ok = false;
    BIS_json_wert_t* groß = bis_json_parsen(&sp, bis_text("[1e400,-1e400,2.75]"), &groß_ok);
    TEST_ANNAHME(groß_ok, "JSON mit großen Zahlen");
    TEST_ANNAHME(bis_json_feld_element(groß, 0)->ganz == INT64_MIN && bis_json_feld_element(groß, 1)->ganz == INT64_MIN &&
        bis_json_feld_element(groß, 2)->ganz == 2, "Ganzzahl aus einer Kommazahl");

    // 2. Schreiber-Roundtrip
    BIS_json_schreiber_t s;
    bis_json_schreiber_init(&s, schöpfer->bs);
    bis_json_schreiber_zeichen(&s, '{');
    bis_json_schreiber_schlüssel(&s, "gruß");
    bis_json_schreiber_str(&s, bis_text("Hallo \"Welt\"\nÄÖÜß"));
    bis_json_schreiber_zeichen(&s, '}');

    w32 ok2 = false;
    BIS_json_wert_t* w2 = bis_json_parsen(&sp, bis_json_schreiber_text(&s), &ok2);
    TEST_ANNAHME(ok2 && w2 != NULL, "Geschriebenes JSON muss wieder parsebar sein");
    TEST_ANNAHME(
        bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(w2, "gruß")), bis_text("Hallo \"Welt\"\nÄÖÜß")),
        "JSON-Schreiber-Roundtrip mit Umlauten & Escapes fehlgeschlagen");
    bis_json_schreiber_zerstören(&s);

    // 3. Defektes JSON und tiefe Verschachtelung dürfen niemals abstürzen
    w32 ok_kaputt = true;
    TEST_ANNAHME(bis_json_parsen(&sp, bis_text("{kaputt"), &ok_kaputt) == NULL && !ok_kaputt, "Defektes JSON muss fehlschlagen");

    char tief[256];
    for (g32 i = 0; i < 100; ++i) tief[i] = '[';
    for (g32 i = 0; i < 100; ++i) tief[100 + i] = ']';
    tief[200] = '\0';
    w32 ok_tief = true;
    TEST_ANNAHME(bis_json_parsen(&sp, bis_text(tief), &ok_tief) == NULL && !ok_tief, "Tiefenschutz muss greifen");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
