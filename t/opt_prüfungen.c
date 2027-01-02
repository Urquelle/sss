#include "opt_prüfungen.h"

#include "spf/backend.h"
#include "spf/comptime.h"
#include "spf/lexer.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/zone.h"

#include <string.h>

Opt_Prüfer
opt_prüfer(void)
{
    Opt_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

void
opt_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Opt_Prüfer* prüfer,
    BIS_text_t name,
    Opt_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
opt_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    Opt_Prüfer* prüfer,
    FILE* ausgabe)
{
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Block-Parameter Verifier & Parallel-Kopie-Zyklus"), opt_prüfer_block_parameter_und_parallel_kopie_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Mem2Reg Dominator-Baum, Schleifen & Adress-Schutz"), opt_prüfer_mem2reg_schleifen_und_adressen_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Mem2Reg lokale Variablen in Schleifen (NULLEN)"), opt_prüfer_mem2reg_nullen_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Constant Folding, Zweig-Faltung & Sicherheits-Erhalt"), opt_prüfer_konstanten_falten_und_sicherheit_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt CFG-Vereinfachung & Dead Code Elimination"), opt_prüfer_cfg_und_dce_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Funktions-Inlining (-O2 vs -Os & Mehrfach-Rückgabe)"), opt_prüfer_inlining_o2_os_und_mehrfach_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Verbunde zerlegen"), opt_prüfer_verbunde_zerlegen_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Gleiche Werte zusammenfassen"), opt_prüfer_gleiche_werte_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Einbetten von Routinen mit eigenen Plätzen"), opt_prüfer_einbetten_mit_plätzen_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Tote Ladebefehle entfernen"), opt_prüfer_tote_ladebefehle_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Zeiger verschiedener Typen"), opt_prüfer_typregel_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Schleifen umstellen und leeren"), opt_prüfer_schleifen_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Grenzprüfungen streichen"), opt_prüfer_grenzprüfungen_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt Plätze zusammenlegen"), opt_prüfer_plätze_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt 0 in leere Plätze"), opt_prüfer_leere_plätze_prüfen, ausgabe);
    opt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Opt E2E-Parität über alle Profile (-O0/-O1/-O2/-Os)"), opt_prüfer_e2e_parität_o0_bis_os_prüfen, ausgabe);
}

static SPF_ir_modul_t*
qs_opt_quelle_zu_ir(
    BIS_speicher_t* sp,
    SPF_schöpfer_t* schöpfer,
    const char* quelltext,
    SPF_sicherheits_modus_e modus,
    SPF_diagnostik_t** diag_erg)
{
    SPF_diagnostik_t* diag = spf_diagnostik(sp);
    if (diag_erg != NULL) *diag_erg = diag;

    BIS_text_t datei = bis_text("opt_test.sss");
    SPF_lexer_t* lex = spf_lexer(sp, datei, bis_text((char*)quelltext));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lex, 0);
    spf_diagnostik_übernehmen(sp, diag, &lex->diagnostik);

    SPF_syntax_t* syn = spf_syntax(schöpfer, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);
    spf_diagnostik_übernehmen(sp, diag, &syn->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag)) return NULL;

    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), system);
    sem_system_zone_init(sp, system);
    SEM_t* sem = sem_neu(sp, asb, system, global);
    sem_starten(schöpfer, sem, true);
    spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag)) return NULL;

    SPF_comptime_optionen_t ct_opt = { .max_schritte = 10000, .ausgabe = NULL, .ausgabe_puffer = NULL };
    if (!spf_comptime_ausführen(sp, schöpfer, asb, sem, ct_opt))
    {
        spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);
        return NULL;
    }

    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, schöpfer, asb, sem);
    senker->sicherheits_modus = modus;
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    spf_diagnostik_übernehmen(sp, diag, senker->diagnostik);
    return modul;
}

static g32
qs_opt_zähle_op(const SPF_ir_routine_t* r, SPF_ir_op_e op)
{
    g32 z = 0;
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 bi = 0; bi < b_anz; ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            if (bis_sf_element(&b->anweisungen, ai)->op == op)
            {
                z += 1;
            }
        }
    }
    return z;
}

static SPF_backend_ergebnis_t
qs_opt_vm_ausführen(BIS_speicher_t* sp, SPF_ir_modul_t* modul, SPF_diagnostik_t* diag)
{
    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(sp, modul, diag);
    if (artefakt == NULL)
    {
        return (SPF_backend_ergebnis_t){ .erfolgreich = false, .fehler_text = bis_text("VM-Uebersetzung fehlgeschlagen") };
    }
    SPF_backend_optionen_t opt = {0};
    return vm.Ausführen(sp, artefakt, bis_text("Ausführen"), opt);
}

Prüfung_Ergebnis
opt_prüfer_block_parameter_und_parallel_kopie_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(128));

    // Handgebaute SSA-Routine mit Parallel-Kopie-Tauschzyklus:
    // bb_0: a=10, b=20, i=0 -> sprung bb_1(10; 20; 0)
    // bb_1(%pa, %pb, %pi): wenn %pi < 5 -> bb_2 else bb_3
    // bb_2: %ni = %pi + 1 -> sprung bb_1(%pb; %pa; %ni)  <-- ZYKLUS (%pa <-> %pb)!
    // bb_3: ergo %pa * 100 + %pb   (nach 5 Tauschen: pa=20, pb=10 -> 2010!)
    SPF_ir_modul_t* modul = spf_ir_modul_erstellen(&sp);
    spf_ir_modul_init(&sp, modul);
    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(&sp, modul, bis_text("Ausführen"), SPF_IR_TYP_G32);
    modul->haupt_routine_id = r->id;

    SPF_ir_block_t* b0 = spf_ir_block_hinzufügen(&sp, r, bis_text("einstieg"));
    SPF_ir_block_t* b1 = spf_ir_block_hinzufügen(&sp, r, bis_text("kopf"));
    SPF_ir_block_t* b2 = spf_ir_block_hinzufügen(&sp, r, bis_text("rumpf"));
    SPF_ir_block_t* b3 = spf_ir_block_hinzufügen(&sp, r, bis_text("ende"));

    g32 pa = spf_ir_block_parameter_hinzufügen(&sp, r, b1->id, SPF_IR_TYP_G32);
    g32 pb = spf_ir_block_parameter_hinzufügen(&sp, r, b1->id, SPF_IR_TYP_G32);
    g32 pi = spf_ir_block_parameter_hinzufügen(&sp, r, b1->id, SPF_IR_TYP_G32);

    // bb_0
    g32 c10 = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    g32 c20 = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    g32 c0  = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    spf_ir_anweisung_anfügen(&sp, r, b0->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = c10, .op1 = -1, .op2 = -1, .ganz_wert = 10 });
    spf_ir_anweisung_anfügen(&sp, r, b0->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = c20, .op1 = -1, .op2 = -1, .ganz_wert = 20 });
    spf_ir_anweisung_anfügen(&sp, r, b0->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = c0,  .op1 = -1, .op2 = -1, .ganz_wert = 0 });
    g32 a0 = (g32)bis_sf_anzahl(&r->aufruf_argumente);
    bis_sf_hinzufügen(&sp, &r->aufruf_argumente, c10);
    bis_sf_hinzufügen(&sp, &r->aufruf_argumente, c20);
    bis_sf_hinzufügen(&sp, &r->aufruf_argumente, c0);
    spf_ir_anweisung_anfügen(&sp, r, b0->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_SPRUNG, .typ = SPF_IR_TYP_EINHEIT, .ziel = -1, .op1 = -1, .op2 = -1,
        .block_dann = b1->id, .block_sonst = -1, .arg_start = a0, .arg_anzahl = 3 });

    // bb_1
    g32 c5 = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    g32 bed = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_BOOL);
    spf_ir_anweisung_anfügen(&sp, r, b1->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = c5, .op1 = -1, .op2 = -1, .ganz_wert = 5 });
    spf_ir_anweisung_anfügen(&sp, r, b1->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KLEINER, .typ = SPF_IR_TYP_BOOL, .ziel = bed, .op1 = pi, .op2 = c5 });
    spf_ir_anweisung_anfügen(&sp, r, b1->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_VERZWEIGUNG, .typ = SPF_IR_TYP_EINHEIT, .ziel = -1, .op1 = bed, .op2 = -1,
        .block_dann = b2->id, .block_sonst = b3->id });

    // bb_2: Parallel-Kopie-Tausch (%pb, %pa, %pi + 1)
    g32 c1 = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    g32 ni = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    spf_ir_anweisung_anfügen(&sp, r, b2->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = c1, .op1 = -1, .op2 = -1, .ganz_wert = 1 });
    spf_ir_anweisung_anfügen(&sp, r, b2->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_ADD, .typ = SPF_IR_TYP_G32, .ziel = ni, .op1 = pi, .op2 = c1 });
    g32 a2 = (g32)bis_sf_anzahl(&r->aufruf_argumente);
    bis_sf_hinzufügen(&sp, &r->aufruf_argumente, pb);
    bis_sf_hinzufügen(&sp, &r->aufruf_argumente, pa);
    bis_sf_hinzufügen(&sp, &r->aufruf_argumente, ni);
    spf_ir_anweisung_anfügen(&sp, r, b2->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_SPRUNG, .typ = SPF_IR_TYP_EINHEIT, .ziel = -1, .op1 = -1, .op2 = -1,
        .block_dann = b1->id, .block_sonst = -1, .arg_start = a2, .arg_anzahl = 3 });

    // bb_3
    g32 c100 = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    g32 prod = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    g32 sum  = spf_ir_wert_neu(&sp, r, SPF_IR_TYP_G32);
    spf_ir_anweisung_anfügen(&sp, r, b3->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = c100, .op1 = -1, .op2 = -1, .ganz_wert = 100 });
    spf_ir_anweisung_anfügen(&sp, r, b3->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_MUL, .typ = SPF_IR_TYP_G32, .ziel = prod, .op1 = pa, .op2 = c100 });
    spf_ir_anweisung_anfügen(&sp, r, b3->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_ADD, .typ = SPF_IR_TYP_G32, .ziel = sum, .op1 = prod, .op2 = pb });
    spf_ir_anweisung_anfügen(&sp, r, b3->id, (SPF_ir_anweisung_t){ .op = SPF_IR_OP_RÜCKGABE, .typ = SPF_IR_TYP_EINHEIT, .ziel = -1, .op1 = sum, .op2 = -1 });

    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    TEST_ANNAHME(spf_ir_modul_prüfen(&sp, modul, diag), "Block-Parameter-IR muss Verifier bestehen");

    SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
    TEST_ANNAHME(erg.erfolgreich, "Parallel-Kopie-Zyklus auf VM fehlgeschlagen");
    TEST_ANNAHME_GL_G32(2010, erg.rückgabe_ganz, "5x Tauschen (10,20) muss 20*100+10 = 2010 ergeben");

    // Verifier muss falsche Argumentanzahl bei Block-Parametern abweisen
    SPF_ir_anweisung_t* kaputt = bis_sf_element(&b0->anweisungen, bis_sf_anzahl(&b0->anweisungen) - 1);
    kaputt->arg_anzahl = 2;
    SPF_diagnostik_t* diag_err = spf_diagnostik(&sp);
    TEST_ANNAHME(!spf_ir_modul_prüfen(&sp, modul, diag_err), "Verifier muss falsche Block-Parameter-Anzahl erkennen");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_mem2reg_schleifen_und_adressen_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    const char* quelltext =
        "SchleifeSkalar || (n | G32) -> G32\n"
        "{\n"
        "    summe | G32 = 0.\n"
        "    i | G32 = 1.\n"
        "    solange i <= n\n"
        "    {\n"
        "        wenn i % 2 == 0 { summe += i * 2. } sonst { summe += i. }\n"
        "        i += 1.\n"
        "    }\n"
        "    ergo summe.\n"
        "}\n"
        "MitAdresse || () -> G32\n"
        "{\n"
        "    a | G32 = 10.\n"
        "    p | *G32 = &a.\n"
        "    *p = 32.\n"
        "    b | G32 = 10.\n"
        "    ergo a + b.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    ergo SchleifeSkalar(10) + MitAdresse().\n"
        "}\n";

    SPF_diagnostik_t* diag = NULL;
    SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelltext, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Generierung fehlgeschlagen");

    SPF_ir_routine_t* r_schleife = spf_ir_routine_suchen(modul, bis_text("SchleifeSkalar"));
    SPF_ir_routine_t* r_adr = spf_ir_routine_suchen(modul, bis_text("MitAdresse"));
    TEST_ANNAHME(qs_opt_zähle_op(r_schleife, SPF_IR_OP_ALLOKA) >= 2, "Vor Mem2Reg muessen lokale ALLOKAs existieren");

    SPF_opt_statistik_t stat = {0};
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, SPF_OPT_STUFE_O1, diag, &stat), "Mem2Reg/O1 fehlgeschlagen");
    TEST_ANNAHME(stat.mem2reg_variablen >= 3, "Mem2Reg muss skalare Variablen befoerdern");
    TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(r_schleife, SPF_IR_OP_ALLOKA), "SchleifeSkalar darf nach Mem2Reg 0 ALLOKAs haben");
    TEST_ANNAHME(qs_opt_zähle_op(r_adr, SPF_IR_OP_ALLOKA) == 1, "Adressgenommene Variable &a muss ALLOKA behalten, b wird befoerdert");

    // Verifizieren dass SchleifeSkalar echte Block-Parameter erhalten hat
    w32 hat_block_params = false;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r_schleife->blöcke); ++bi)
    {
        if (bis_sf_anzahl(&bis_sf_element(&r_schleife->blöcke, bi)->parameter) > 0)
        {
            hat_block_params = true;
            break;
        }
    }
    TEST_ANNAHME(hat_block_params, "Mem2Reg muss Block-Parameter an Schleifen-/Merge-Bloecken einfuegen");

    SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
    TEST_ANNAHME(erg.erfolgreich, "Ausfuehrung nach Mem2Reg fehlgeschlagen");
    // 1 + 4 + 3 + 8 + 5 + 12 + 7 + 16 + 9 + 20 = 85; MitAdresse = 42; gesamt = 127
    TEST_ANNAHME_GL_G32(127, erg.rückgabe_ganz, "Ergebnis nach Mem2Reg muss exakt 127 sein");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Variablen im Rumpf einer Schleife nullt der Senker in jeder Runde; auch sie gehören in Register
Prüfung_Ergebnis
opt_prüfer_mem2reg_nullen_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    const char* quelltext =
        "Innen || (n | G32) -> G32\n"
        "{\n"
        "    s | G32 = 0.\n"
        "    für i | 0..n { für j | 0..n { k |= i * j. s += k. } }\n"
        "    ergo s.\n"
        "}\n"
        "Bedingt || (n | G32) -> G32\n"
        "{\n"
        "    s | G32 = 0.\n"
        "    für i | 0..n\n"
        "    {\n"
        "        x | G32 = {}.\n"
        "        d | D32 = {}.\n"
        "        wenn i % 2 == 0 { x = i. d = 0,5. }\n"
        "        s += x + G32(d * 4,0).\n"
        "    }\n"
        "    ergo s.\n"
        "}\n"
        "Verbund || schablone { a | G32. b | G32. }\n"
        "Teil || (n | G32) -> G32\n"
        "{\n"
        "    s | G32 = 0.\n"
        "    für i | 0..n { v | Verbund = {}. v/a = i. s += v/a + v/b. }\n"
        "    ergo s.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo Innen(4) * 1000 + Bedingt(5) * 10 + Teil(4). }\n";

    SPF_diagnostik_t* diag = NULL;
    SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelltext, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Generierung fehlgeschlagen");
    SPF_ir_routine_t* innen = spf_ir_routine_suchen(modul, bis_text("Innen"));
    SPF_ir_routine_t* bedingt = spf_ir_routine_suchen(modul, bis_text("Bedingt"));
    TEST_ANNAHME(qs_opt_zähle_op(innen, SPF_IR_OP_NULLEN) >= 2, "Vorher nullt jede Runde j und k");

    SPF_opt_statistik_t stat = {0};
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, SPF_OPT_STUFE_O1, diag, &stat), "O1 fehlgeschlagen");
    SPF_ir_routine_t* beide[2] = { innen, bedingt };
    for (g32 i = 0; i < 2; ++i)
    {
        TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(beide[i], SPF_IR_OP_ALLOKA), "Einfache Variablen brauchen keinen Speicher");
        TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(beide[i], SPF_IR_OP_NULLEN), "Nullen wird zum Wert 0");
        TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(beide[i], SPF_IR_OP_LADEN), "Nichts mehr zu laden");
    }

    // Außen laufen s und i um, innen s und j; k überlebt keine Runde und darf nicht mitreisen
    g32 meiste = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&innen->blöcke); ++bi)
    {
        g32 anzahl = (g32)bis_sf_anzahl(&bis_sf_element(&innen->blöcke, bi)->parameter);
        meiste = anzahl > meiste ? anzahl : meiste;
    }
    TEST_ANNAHME_GL_G32(2, meiste, "Tote Variablen bekommen keinen Blockparameter");

    SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
    TEST_ANNAHME(erg.erfolgreich, "Ausführung fehlgeschlagen");
    // Innen: (0+1+2+3)² = 36; Bedingt: 0+2+4 und dreimal 2 = 12; Teil: 6
    TEST_ANNAHME_GL_G32(36126, erg.rückgabe_ganz, "Jede Runde beginnt mit 0");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_konstanten_falten_und_sicherheit_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    // 1. Reines Constant Folding + Branch Folding
    const char* q_fold =
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | G32 = (2 + 3 * 4) * 3.\n"
        "    wenn a == 42\n"
        "    {\n"
        "        ergo a + 0.\n"
        "    }\n"
        "    sonst\n"
        "    {\n"
        "        ergo 999.\n"
        "    }\n"
        "}\n";

    SPF_diagnostik_t* diag = NULL;
    SPF_ir_modul_t* m1 = qs_opt_quelle_zu_ir(&sp, &schöpfer, q_fold, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
    SPF_opt_statistik_t stat = {0};
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, m1, SPF_OPT_STUFE_O2, diag, &stat), "O2 auf q_fold fehlgeschlagen");
    TEST_ANNAHME(stat.konstanten_gefaltet > 0, "Konstanten muessen gefaltet worden sein");
    TEST_ANNAHME(stat.zweige_gefaltet > 0, "Konstanter Zweig muss gefaltet worden sein");

    SPF_ir_routine_t* r1 = spf_ir_routine_suchen(m1, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(1, (g32)bis_sf_anzahl(&r1->blöcke), "Konstantes wenn/sonst muss auf 1 Block kollabieren");

    SPF_backend_ergebnis_t erg1 = qs_opt_vm_ausführen(&sp, m1, diag);
    TEST_ANNAHME(erg1.erfolgreich && erg1.rückgabe_ganz == 42, "Gefaltete Routine muss 42 liefern");

    // 2. Sicherheits-Erhalt in ReleaseSicher: Ueberlauf darf NICHT weggefaltet werden!
    const char* q_ov =
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | N8 = 250.\n"
        "    c | N8 = 20.\n"
        "    b | N8 = a + c.\n"
        "    ergo G32(b).\n"
        "}\n";
    SPF_diagnostik_t* diag2 = NULL;
    SPF_ir_modul_t* m2 = qs_opt_quelle_zu_ir(&sp, &schöpfer, q_ov, SPF_SICHERHEIT_RELEASE_SICHER, &diag2);
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, m2, SPF_OPT_STUFE_O2, diag2, NULL), "O2 auf ReleaseSicher fehlgeschlagen");
    SPF_backend_ergebnis_t erg2 = qs_opt_vm_ausführen(&sp, m2, diag2);
    TEST_ANNAHME(!erg2.erfolgreich, "In ReleaseSicher muss N8-Ueberlauf auch unter -O2 weiterhin paniken");

    // 3. In ReleaseSchnell darf derselbe Ausdruck gefaltet werden
    SPF_diagnostik_t* diag3 = NULL;
    SPF_ir_modul_t* m3 = qs_opt_quelle_zu_ir(&sp, &schöpfer, q_ov, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag3);
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, m3, SPF_OPT_STUFE_O2, diag3, NULL), "O2 auf ReleaseSchnell fehlgeschlagen");
    SPF_backend_ergebnis_t erg3 = qs_opt_vm_ausführen(&sp, m3, diag3);
    TEST_ANNAHME(erg3.erfolgreich && erg3.rückgabe_ganz == 14, "In ReleaseSchnell ergibt (250 + 20) mod 256 = 14");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_cfg_und_dce_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    const char* quelltext =
        "Ausführen || () -> G32\n"
        "{\n"
        "    tot1 | G32 = 100 * 200 + 300.\n"
        "    tot2 | G32 = tot1 * 7.\n"
        "    wenn unwahr\n"
        "    {\n"
        "        ergo tot2.\n"
        "    }\n"
        "    ergo 77.\n"
        "}\n";

    SPF_diagnostik_t* diag = NULL;
    SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelltext, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
    SPF_opt_statistik_t stat = {0};
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, SPF_OPT_STUFE_O1, diag, &stat), "O1 auf DCE-Test fehlgeschlagen");
    TEST_ANNAHME(stat.blöcke_entfernt >= 1, "Unerreichbarer wenn-unwahr-Block muss entfernt werden");
    TEST_ANNAHME(stat.tote_anweisungen_entfernt >= 2, "Tote Berechnungen muessen durch DCE entfernt werden");

    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(1, (g32)bis_sf_anzahl(&r->blöcke), "Nach CFG-Simplify darf nur 1 Block uebrig sein");
    TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(r, SPF_IR_OP_MUL), "Tote Multiplikationen muessen entfernt sein");

    SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
    TEST_ANNAHME(erg.erfolgreich && erg.rückgabe_ganz == 77, "DCE darf Ergebnis 77 nicht veraendern");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_inlining_o2_os_und_mehrfach_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());

    const char* quelltext =
        "Addiere || (a | G32; b | G32) -> G32 { ergo a + b. }\n"
        "TeileUndRest || (a | G32; b | G32) -> (q | G32; r | G32)\n"
        "{\n"
        "    ergo a : b; a % b.\n"
        "}\n"
        "Fak || (n | G32) -> G32\n"
        "{\n"
        "    wenn n <= 1 { ergo 1. }\n"
        "    ergo n * Fak(n - 1).\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    s | G32 = Addiere(10; 20).\n"
        "    q; r |= TeileUndRest(25; 4).\n"
        "    f | G32 = Fak(3).\n"
        "    ergo s + q + r + f.\n"
        "}\n";

    // -O2 muss Addiere und TeileUndRest einbetten, Fak (rekursiv) aber als AUFRUF belassen
    SPF_diagnostik_t* diag = NULL;
    SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelltext, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
    SPF_opt_statistik_t stat = {0};
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, SPF_OPT_STUFE_O2, diag, &stat), "O2 Inlining fehlgeschlagen");
    TEST_ANNAHME(stat.aufrufe_eingebettet >= 2, "Addiere und TeileUndRest muessen unter -O2 eingebettet werden");

    SPF_ir_routine_t* r_haupt = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(1, qs_opt_zähle_op(r_haupt, SPF_IR_OP_AUFRUF), "Nur rekursiver Fak-Aufruf darf uebrig bleiben");

    SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
    // s=30, q=6, r=1, f=6 -> 43
    TEST_ANNAHME(erg.erfolgreich && erg.rückgabe_ganz == 43, "Ergebnis nach Inlining muss 43 sein");

    // Steht eine Schablone vorn in den Rückgaben, folgen die Ergebnisse dem Aufruf nicht direkt (sss-kb6g)
    SPF_diagnostik_t* diag_t = NULL;
    SPF_ir_modul_t* modul_t = qs_opt_quelle_zu_ir(&sp, &schöpfer,
        "P || schablone { x | G32. y | G32. }\n"
        "Tausche || (a | *P; b | *P) -> (P; P) { ergo *b; *a. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    f | [2]P = { { /x = 1; /y = 2 }; { /x = 3; /y = 4 } }.\n"
        "    f[0]; f[1] = Tausche(&f[0]; &f[1]).\n"
        "    ergo f[0]/x * 1000 + f[0]/y * 100 + f[1]/x * 10 + f[1]/y.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, &diag_t);
    SPF_opt_statistik_t stat_t = {0};
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul_t, SPF_OPT_STUFE_O2, diag_t, &stat_t), "O2 mit Schablonen-Rückgaben fehlgeschlagen");
    TEST_ANNAHME(stat_t.aufrufe_eingebettet >= 1, "Tausche muss unter -O2 eingebettet werden");
    SPF_backend_ergebnis_t erg_t = qs_opt_vm_ausführen(&sp, modul_t, diag_t);
    TEST_ANNAHME(erg_t.erfolgreich && erg_t.rückgabe_ganz == 3412, "Tausch zweier Elemente nach Inlining muss 3412 liefern");

    // -Os muss ebenfalls gueltig laufen und 43 liefern
    SPF_diagnostik_t* diag_s = NULL;
    SPF_ir_modul_t* modul_s = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelltext, SPF_SICHERHEIT_RELEASE_KLEIN, &diag_s);
    TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul_s, SPF_OPT_STUFE_OS, diag_s, NULL), "Os Optimierung fehlgeschlagen");
    SPF_backend_ergebnis_t erg_s = qs_opt_vm_ausführen(&sp, modul_s, diag_s);
    TEST_ANNAHME(erg_s.erfolgreich && erg_s.rückgabe_ganz == 43, "Ergebnis unter -Os muss ebenfalls 43 sein");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Übersetzt ohne und mit Optimierung; beide müssen `soll` liefern. NULL: Das war nicht so
static SPF_ir_modul_t*
qs_opt_beide_stufen(
    BIS_speicher_t* sp,
    SPF_schöpfer_t* schöpfer,
    const char* quelltext,
    SPF_sicherheits_modus_e modus,
    g64 soll,
    SPF_opt_statistik_t* stat)
{
    SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    SPF_ir_modul_t* modul = NULL;
    for (g32 k = 0; k < 2; ++k)
    {
        SPF_diagnostik_t* diag = NULL;
        modul = qs_opt_quelle_zu_ir(sp, schöpfer, quelltext, modus, &diag);
        if (modul == NULL || !spf_opt_modul_ausführen(sp, schöpfer, modul, stufen[k], diag, stat))
        {
            return NULL;
        }
        SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(sp, modul, diag);
        if (!erg.erfolgreich || erg.rückgabe_ganz != soll)
        {
            printf("Stufe %d liefert %lld statt %lld\n", (int)stufen[k], (long long)erg.rückgabe_ganz, (long long)soll);
            return NULL;
        }
    }
    return modul;
}

Prüfung_Ergebnis
opt_prüfer_verbunde_zerlegen_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
    SPF_opt_statistik_t stat = {0};

    // Kopien zwischen Verbunden, auch verschachtelten und mit Füllbytes, werden zu Werten in Registern
    SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer,
        "Punkt || schablone { x | G32. y | G64. z | N8. }\n"
        "Strecke || schablone { von | Punkt. bis | Punkt. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    p | Punkt = { /x = 1; /y = 2; /z = 3 }.\n"
        "    s | Strecke = { /von = p }.\n"
        "    für i | 0..4\n"
        "    {\n"
        "        s/bis = s/von. s/bis/y += 10. q | Strecke = s. s/von = q/bis.\n"
        "    }\n"
        "    ergo G32(s/von/y) + s/bis/x * 100 + G32(s/von/z) * 1000.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 3142, &stat);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "Verbunde: Ergebnis mit und ohne Optimierung muss 3142 sein");
    TEST_ANNAHME(stat.verbunde_zerlegt >= 3, "Alle drei Verbunde müssen zerlegt werden");
    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(r, SPF_IR_OP_ALLOKA), "Kein Verbund darf im Speicher bleiben");
    TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(r, SPF_IR_OP_KOPIEREN), "Keine Kopie darf bleiben");

    // Wer den Platz über einen laufenden Index oder aus einer anderen Routine erreicht, muss alle Schreibzugriffe sehen
    TEST_ANNAHME_IST_NICHT_NULL(qs_opt_beide_stufen(&sp, &schöpfer,
        "Punkt || schablone { x | G32. y | G32. }\n"
        "Fak || (z | *Punkt; n | G32) -> G32 { wenn n <= 0 { ergo z/x. } z/x += n. ergo Fak(z; n - 1). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    f | [4]G32. p | Punkt. summe | G32 = 0.\n"
        "    für i | 0..4 { f[i] = G32(i) * 3. }\n"
        "    f[2] = 50.\n"
        "    für i | 0..4 { summe += f[i]. }\n"
        "    p/x = 5. q | Punkt = p. r | G32 = Fak(&p; 3).\n"
        "    ergo summe * 1000 + p/x * 100 + q/x * 10 + r - 11.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 62000 + 1100 + 50, &stat), "Erreichbare Plätze müssen ihren Inhalt behalten");

    // In einer Variante liegen verschiedene Typen übereinander
    TEST_ANNAHME_IST_NICHT_NULL(qs_opt_beide_stufen(&sp, &schöpfer,
        "Form || variante(N8) { Leer = 0. Wert | G64. Paar | (G32; G32). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    summe | G32 = 0.\n"
        "    für i | 0..6\n"
        "    {\n"
        "        f | Form = /Leer.\n"
        "        wenn i % 3 == 1 { f = /Wert(7). }\n"
        "        wenn i % 3 == 2 { f = /Paar(G32(i); 100). }\n"
        "        g | Form = f.\n"
        "        summe += weiche g { /Leer => 1. /Wert(x) => G32(x). /Paar(a; b) => a + b. }.\n"
        "    }\n"
        "    ergo summe.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 2 + 14 + 207, &stat), "Varianten müssen ihren Inhalt behalten");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_gleiche_werte_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
    SPF_opt_statistik_t stat = {0};

    // Zweimal dieselbe Rechnung über denselben geladenen Wert
    SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer,
        "Rechne || (z | *G32; k | G32) -> G32 { ergo *z * k + k * *z. }\n"
        "Ausführen || () -> G32 { w | G32 = 6. ergo Rechne(&w; 7). }\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 84, &stat);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "Gleiche Rechnung: Ergebnis muss 84 sein");
    TEST_ANNAHME(stat.gleiche_werte > 0, "Gleiche Werte müssen zusammengefasst werden");
    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Rechne"));
    TEST_ANNAHME_GL_G32(1, qs_opt_zähle_op(r, SPF_IR_OP_LADEN), "Einmal laden reicht");
    TEST_ANNAHME_GL_G32(1, qs_opt_zähle_op(r, SPF_IR_OP_MUL) + qs_opt_zähle_op(r, SPF_IR_OP_MUL_UMBRUCH), "Einmal malnehmen reicht");

    // Dazwischen ändert jemand den Speicher: über einen zweiten Zeiger, in einem Zweig, in der Runde davor, in einem Aufruf
    TEST_ANNAHME_IST_NICHT_NULL(qs_opt_beide_stufen(&sp, &schöpfer,
        "Ruf || (z | *G32; n | G32) -> G32 { wenn n <= 0 { *z += 1. ergo 0. } ergo Ruf(z; n - 1). }\n"
        "Alias || (a | *G32; b | *G32) -> G32 { x | G32 = *a. *b = x + 1. ergo *a * 10 + x. }\n"
        "Zweig || (a | *G32; b | *G32; k | G32) -> G32 { x | G32 = *a. wenn k > 0 { *b = 9. } ergo *a * 10 + x. }\n"
        "Runde || (a | *G32; b | *G32) -> G32 { x | G32 = *a. für i | 0..3 { x = x * 2 + *a. *b += 1. } ergo x. }\n"
        "Gerufen || (a | *G32) -> G32 { x | G32 = *a. Ruf(a; 2). ergo *a * 10 + x. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    w | G32 = 1. s | G32 = Alias(&w; &w).\n"     // 21
        "    w = 1. s = s * 100 + Zweig(&w; &w; 1).\n"      // 91
        "    w = 1. s = s * 100 + Runde(&w; &w).\n"         // 1 -> 3 -> 8 -> 19
        "    w = 1. s = s * 100 + Gerufen(&w).\n"           // 21
        "    ergo s.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 21911921, &stat), "Nach einer Änderung muss neu geladen werden");

    // Dieselbe Bedingung unter sich selbst ist entschieden
    modul = qs_opt_beide_stufen(&sp, &schöpfer,
        "Stufe || (i | G32; n | G32) -> G32\n"
        "{\n"
        "    wenn i < n { wenn i < n { ergo 1. } ergo 2. }\n"
        "    wenn i < n { ergo 3. }\n"
        "    ergo 4.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo Stufe(1; 2) * 10 + Stufe(2; 1). }\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 14, &stat);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "Bedingungen: Ergebnis muss 14 sein");
    r = spf_ir_routine_suchen(modul, bis_text("Stufe"));
    TEST_ANNAHME_GL_G32(1, qs_opt_zähle_op(r, SPF_IR_OP_VERZWEIGUNG), "Eine Verzweigung reicht");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_einbetten_mit_plätzen_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
    SPF_opt_statistik_t stat = {0};

    // Kette von Aufrufen mit Verbunden, einer davon mit mehreren Rückgabestellen: Alles landet im Aufrufer
    SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer,
        "Vek || schablone { x | G32. y | G32. z | G32. }\n"
        "Plus || (a | Vek; b | Vek) -> Vek { ergo { /x = a/x + b/x; /y = a/y + b/y; /z = a/z + b/z }. }\n"
        "Kappe || (a | Vek; n | G32) -> Vek { wenn a/x > n { ergo { /x = n; /y = a/y }. } ergo a. }\n"
        "Schritt || (a | Vek; b | Vek) -> Vek { ergo Kappe(Plus(a; b); 30). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    ort | Vek. tempo | Vek = { /x = 4; /y = 2; /z = 1 }.\n"
        "    für i | 0..10 { ort = Schritt(ort; tempo). }\n"
        "    ergo ort/x * 10000 + ort/y * 100 + ort/z.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 302000, &stat);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "Vektoren: Ergebnis muss 302000 sein");
    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(r, SPF_IR_OP_AUFRUF), "Kein Aufruf darf bleiben");
    TEST_ANNAHME_GL_G32(0, qs_opt_zähle_op(r, SPF_IR_OP_ALLOKA), "Kein Verbund darf im Speicher bleiben");

    // Ein Platz der Gerufenen ist bei jedem Aufruf wieder null, auch wenn er in der Schleife des Aufrufers liegt
    modul = qs_opt_beide_stufen(&sp, &schöpfer,
        "Zähle || (n | G32) -> G32 { f | [4]G32. f[n] += 1. f[3] += 1. ergo f[n] * 10 + f[3]. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    s | G32 = 0.\n"
        "    für i | 0..4 { s = s * 7 + Zähle(i). }\n"
        "    ergo s.\n"
        "}\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, ((11 * 7 + 11) * 7 + 11) * 7 + 22, &stat);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "Der Platz muss bei jedem Aufruf null sein");
    TEST_ANNAHME(stat.aufrufe_eingebettet >= 1, "Auch eine Routine mit eigenem Feld muss eingebettet werden");

    // Routinen, die sich gegenseitig rufen
    TEST_ANNAHME_IST_NICHT_NULL(qs_opt_beide_stufen(&sp, &schöpfer,
        "Gerade || (n | G32) -> G32 { f | [2]G32. f[0] = n. wenn n == 0 { ergo 1. } ergo Ungerade(f[0] - 1). }\n"
        "Ungerade || (n | G32) -> G32 { f | [2]G32. f[1] = n. wenn n == 0 { ergo 0. } ergo Gerade(f[1] - 1). }\n"
        "Ausführen || () -> G32 { ergo Gerade(10) * 10 + Gerade(7). }\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 10, &stat), "Gegenseitige Aufrufe müssen 10 liefern");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_tote_ladebefehle_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;
    static const struct { SPF_sicherheits_modus_e modus; g32 ladebefehle; } fälle[] = {
        { SPF_SICHERHEIT_DEBUG, 1 },
        { SPF_SICHERHEIT_RELEASE_SICHER, 1 },
        { SPF_SICHERHEIT_RELEASE_SCHNELL, 0 },
        { SPF_SICHERHEIT_RELEASE_KLEIN, 0 },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
        SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
        SPF_opt_statistik_t stat = {0};
        SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer,
            "zahl | G32 = 5.\n"
            "Ausführen || () -> G32 { weg | G32 = zahl. ergo 3. }\n",
            fälle[i].modus, 3, &stat);
        TEST_ANNAHME_IST_NICHT_NULL(modul, "Tote Ladebefehle: Ergebnis muss 3 sein");
        SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
        TEST_ANNAHME_GL_G32(fälle[i].ladebefehle, qs_opt_zähle_op(r, SPF_IR_OP_LADEN),
            "Ungenutztes Laden entfällt nur ohne Prüfungen");
        bis_speicher_scratch_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_typregel_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;
    // P liest *a, schreibt *b und liest *a noch einmal. Zweimal laden muss es nur, wenn b auf dasselbe zeigen darf.
    // Der Aufruf von P in sich selbst verhindert das Einbetten
    static const struct { char* typen; const char* schreiben; const char* aufruf; g32 ladebefehle; } fälle[] = {
        { "a | *G64; b | *D64", "*b = 1,5.", "x | D64 = 0,0. s | G64 = P(&z; &x; 1).", 1 },
        { "a | *G64; b | *G32", "*b = 7.", "x | G32 = 0. s | G64 = P(&z; &x; 1).", 1 },
        { "a | *G64; b | *N64", "*b = 7.", "x | N64 = 0. s | G64 = P(&z; &x; 1).", 2 },
        { "a | *G64; b | *G64", "*b = 7.", "x | G64 = 0. s | G64 = P(&z; &x; 1).", 2 },
        { "a | *G64; b | *N8", "*b = 7.", "x | N8 = 0. s | G64 = P(&z; &x; 1).", 2 },
        { "a | *G64; b | *V", "b/komma = 1,5.", "x | V = { /ganz = 0 }. s | G64 = P(&z; &x; 1).", 2 },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
        SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
        SPF_opt_statistik_t stat = {0};
        char quelle[1024];
        snprintf(quelle, sizeof(quelle),
            "V || vereinigung { ganz | G64. komma | D64. }\n"
            "P || (%s; t | G32) -> G64\n"
            "{\n"
            "    wenn t > 0 { ergo P(a; b; t - 1). }\n"
            "    erst | G64 = *a.\n"
            "    %s\n"
            "    ergo erst * 10 + *a.\n"
            "}\n"
            "Ausführen || () -> G32 { z | G64 = 4. %s ergo G32(s). }\n",
            fälle[i].typen, fälle[i].schreiben, fälle[i].aufruf);
        SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer, quelle, SPF_SICHERHEIT_RELEASE_SCHNELL, 44, &stat);
        TEST_ANNAHME_IST_NICHT_NULL(modul, fälle[i].typen);
        SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("P"));
        TEST_ANNAHME_IST_NICHT_NULL(r, "P muss bleiben");
        TEST_ANNAHME_GL_G32(fälle[i].ladebefehle, qs_opt_zähle_op(r, SPF_IR_OP_LADEN), fälle[i].typen);
        bis_speicher_scratch_zerstören(&sp);
    }

    // Ein Speicherwirt gibt denselben Speicher für einen anderen Typ aus: Das letzte Schreiben muss bleiben
    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
    SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
    SPF_opt_statistik_t stat = {0};
    SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer,
        "P || (a | *G64; b | *D64; t | G32)\n"
        "{\n"
        "    wenn t > 0 { P(a; b; t - 1). ergo. }\n"
        "    *a = 5. *b = 1,5. *a = 5.\n"
        "}\n"
        "Ausführen || () -> G32 { z | G64 = 4. x | D64 = 0,0. P(&z; &x; 1). ergo G32(z). }\n",
        SPF_SICHERHEIT_RELEASE_SCHNELL, 5, &stat);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "Ergebnis muss 5 sein");
    TEST_ANNAHME_GL_G32(3, qs_opt_zähle_op(spf_ir_routine_suchen(modul, bis_text("P")), SPF_IR_OP_SPEICHERN),
        "Gleiches Schreiben darf nach einem fremden Typ nicht entfallen");
    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// So viele Ladebefehle stehen in Blöcken, die in einer Schleife liegen: Sie erreichen sich selbst
static g32
qs_opt_ladebefehle_in_schleifen(BIS_speicher_t* sp, const SPF_ir_routine_t* r)
{
    n64 anzahl = bis_sf_anzahl(&r->blöcke);
    n8* gesehen = sp->Anfordern(sp, (g64)anzahl);
    g32* offen = sp->Anfordern(sp, (g64)anzahl * (g64)sizeof(g32));
    g32 erg = 0;
    for (n64 start = 0; start < anzahl; ++start)
    {
        memset(gesehen, 0, (size_t)anzahl);
        n64 tiefe = 0;
        offen[tiefe++] = (g32)start;
        while (tiefe > 0 && !gesehen[start])
        {
            const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)offen[--tiefe]);
            for (n64 i = 0; i < bis_sf_anzahl(&b->nachfolger); ++i)
            {
                g32 nach = bis_sf_wert(&b->nachfolger, i);
                if (!gesehen[nach])
                {
                    gesehen[nach] = 1;
                    offen[tiefe++] = nach;
                }
            }
        }
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, start);
        for (n64 i = 0; gesehen[start] && i < bis_sf_anzahl(&b->anweisungen); ++i)
        {
            erg += bis_sf_element(&b->anweisungen, i)->op == SPF_IR_OP_LADEN ? 1 : 0;
        }
    }
    return erg;
}

Prüfung_Ergebnis
opt_prüfer_schleifen_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;
    // Der Aufruf von P in sich selbst verhindert das Einbetten
    static const struct { char* name; const char* rumpf; const char* aufruf; g32 soll; g32 ladebefehle; } fälle[] = {
        { "Zeiger und Länge der Sichten bleiben gleich; k/f könnte in k/b liegen",
            "für i | 0..k/a/länge { k/b[i] = D64(k/a[i]) * k/f. s += k/a[i]. }",
            "s | G64 = P(&k; 1). ergo G32(s) * 10 + G32(d[3]).", 108, 2 },
        { "Die Schleife ändert, was sie liest",
            "für i | 0..k/a/länge { s += k/n. k/n = s. }",
            "ergo G32(P(&k; 1)).", 24, 1 },
        { "Der Zeiger führt auf ein Feld, das die Schleife schreibt",
            "für i | 0..k/a/länge { s += *k/z. k/a[i] = s. }",
            "ergo G32(P(&k; 1)).", 12, 1 },
        { "Keine Runde: Der ungültige Zeiger wird nie gelesen",
            "für i | 0..k/leer/länge { s += k/leer[0]. }",
            "ergo G32(P(&k; 1)).", 0, -1 },
        { "Erst die Frage, dann der ungültige Zeiger",
            "für i | 0..k/a/länge { wenn k/n > 1000 { s += k/leer[0]. } s += 1. }",
            "ergo G32(P(&k; 1)).", 4, -1 },
        { "raus und weiter, dahinter zählt der letzte Stand",
            "i | G64 = 0. solange i < k/n { i += 1. wenn i == 2 { weiter. } s += i. wenn s > 7 { raus. } } s = s * 10 + i.",
            "k/n = 6. ergo G32(P(&k; 1)).", 84, 0 },
        { "Schleife in der Schleife",
            "für i | 0..k/a/länge { für j | 0..k/a/länge { s += k/a[j] * k/n. } }",
            "ergo G32(P(&k; 1)).", 120, 3 },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
        SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
        SPF_opt_statistik_t stat = {0};
        char quelle[1536];
        snprintf(quelle, sizeof(quelle),
            "K || schablone { a | []G64. b | []D64. leer | []G64. n | G64. f | D64. z | *G64. }\n"
            "P || (k | *K; t | G32) -> G64\n"
            "{\n"
            "    wenn t > 0 { ergo P(k; t - 1). }\n"
            "    s | G64 = 0.\n"
            "    %s\n"
            "    ergo s.\n"
            "}\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    g | [4]G64. d | [4]D64. keine | []G64.\n"
            "    für i | 0..4 { g[i] = G64(i) + 1. }\n"
            "    k | K = { /a = g; /b = d; /leer = keine; /n = 3; /f = 2,0; /z = &g[1] }.\n"
            "    %s\n"
            "}\n",
            fälle[i].rumpf, fälle[i].aufruf);
        SPF_ir_modul_t* modul = qs_opt_beide_stufen(&sp, &schöpfer, quelle, SPF_SICHERHEIT_RELEASE_SCHNELL, fälle[i].soll, &stat);
        TEST_ANNAHME_IST_NICHT_NULL(modul, fälle[i].name);
        TEST_ANNAHME(stat.schleifen_umgestellt >= 1, fälle[i].name);
        if (fälle[i].ladebefehle >= 0)
        {
            SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("P"));
            TEST_ANNAHME_GL_G32(fälle[i].ladebefehle, qs_opt_ladebefehle_in_schleifen(&sp, r), fälle[i].name);
        }
        bis_speicher_scratch_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

// `bleiben`: so viele Prüfungen der Grenzen stehen danach noch in P. HÄLT_AN: Das Programm muss vorher und nachher anhalten
Prüfung_Ergebnis
opt_prüfer_grenzprüfungen_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;
    enum { HÄLT_AN = -1, EGAL = -1 };
    // a = 1, 2, … 8 und g = 1, 2, … 200. Der Aufruf von P in sich selbst verhindert das Einbetten
    static const struct { char* name; const char* rumpf; g32 soll; g32 bleiben; } fälle[] = {
        { "Der Bereich der Schleife sichert den Zugriff",
            "für i | 0..a/länge { s += a[i]. }", 36, 0 },
        { "Auch die Nachbarn",
            "für i | 1..a/länge - 1 { s += a[i - 1] + a[i + 1]. }", 54, 0 },
        { "Festes Feld und ein Zähler mit Vorzeichen",
            "i | G64 = 0. solange i < 8 { s += f[i]. i += 2. }", 16, 0 },
        { "Rückwärts",
            "i | N64 = a/länge. solange i > 0 { i -= 1. s = s * 2 + a[i]. }", 1793, 0 },
        { "Eine eigene Bedingung genügt",
            "j | N64 = N64(n). wenn j < a/länge { s = a[j]. }", 6, 0 },
        { "Der Rest einer Division",
            "für i | 0..20 { s += f[i % 8]. }", 82, 0 },
        { "Die Länge einer anderen Sicht sagt nichts",
            "für i | 0..a/länge { s += g[i]. }", 36, 1 },
        { "Ein Zähler mit Vorzeichen kann unter null liegen",
            "i | G64 = n - 5. solange i < 8 { s += f[i]. i += 1. }", 36, 1 },
        { "Einer zu viel", "für i | 0..=a/länge { s += a[i]. }", HÄLT_AN, EGAL },
        { "Einer zu viel dahinter", "für i | 0..a/länge { s += a[i + 1]. }", HÄLT_AN, EGAL },
        { "Umbruch unter null", "für i | 0..a/länge { s += a[i -% 1]. }", HÄLT_AN, EGAL },
        { "Ein schmaler Typ schneidet die Zahl ab", "für i | 0..g/länge { s += g[N64(G8(i))]. }", HÄLT_AN, EGAL },
        { "Der Index wächst schneller als der Zähler", "x | G64 = 0. für i | 0..8 { s += a[x]. x += 2. }", HÄLT_AN, EGAL },
        { "Der Zähler läuft unter null", "i | N64 = 8. solange i >= 0 { s += a[i - 1]. i -= 1. }", HÄLT_AN, EGAL },
        { "Der Zähler läuft über seinen Typ", "i | N8 = 250. solange i > 0 { s += 1. i += 1. }", HÄLT_AN, EGAL },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
        char gründe[2][128] = {0};
        for (size_t k = 0; k < sizeof(stufen) / sizeof(stufen[0]); ++k)
        {
            BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
            SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
            char quelle[1536];
            snprintf(quelle, sizeof(quelle),
                "P || (a | []G64; g | []G64; n | G64; t | G32) -> G64\n"
                "{\n"
                "    wenn t > 0 { ergo P(a; g; n; t - 1). }\n"
                "    f | [8]G64. für i | 0..8 { f[i] = G64(i) + 1. }\n"
                "    s | G64 = 0.\n"
                "    %s\n"
                "    ergo s.\n"
                "}\n"
                "Ausführen || () -> G32\n"
                "{\n"
                "    g | [200]G64. für i | 0..200 { g[i] = G64(i) + 1. }\n"
                "    ergo G32(P(g[0..8]; g; 5; 1)).\n"
                "}\n",
                fälle[i].rumpf);
            SPF_diagnostik_t* diag = NULL;
            SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelle, SPF_SICHERHEIT_RELEASE_SICHER, &diag);
            TEST_ANNAHME_IST_NICHT_NULL(modul, fälle[i].name);
            TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, stufen[k], diag, NULL), fälle[i].name);
            SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
            TEST_ANNAHME_GL_G32(fälle[i].soll != HÄLT_AN, erg.erfolgreich, fälle[i].name);
            snprintf(gründe[k], sizeof(gründe[k]), "%.*s", (int)erg.fehler_text.länge, erg.fehler_text.daten);
            if (fälle[i].soll != HÄLT_AN)
            {
                TEST_ANNAHME_GL_G32(fälle[i].soll, (g32)erg.rückgabe_ganz, fälle[i].name);
            }
            if (stufen[k] == SPF_OPT_STUFE_O2 && fälle[i].bleiben != EGAL)
            {
                TEST_ANNAHME_GL_G32(fälle[i].bleiben,
                    qs_opt_zähle_op(spf_ir_routine_suchen(modul, bis_text("P")), SPF_IR_OP_PANIK), fälle[i].name);
            }
            bis_speicher_scratch_zerstören(&sp);
        }
        // Ohne seine Prüfung hielte mancher Zugriff trotzdem an, nur später: am ungültigen Speicher
        TEST_ANNAHME(strcmp(gründe[0], gründe[1]) == 0, fälle[i].name);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_plätze_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;
    enum { EGAL = -1 };
    // `*z` ist { 1; 2; 3; 4 } und für die Routine fremder Speicher, `n` ist 7. W zählt die Felder mit Gewicht; sein
    // veränderlicher Index verhindert, dass ein Platz in Register zerfällt.
    // `höchstens`: so viele KOPIEREN dürfen mit -O2 in P übrig bleiben
    static const struct { char* name; const char* rumpf; g32 soll; g32 höchstens; } fälle[] = {
        { "Eine Kette von Kopien",
            "a | V = *z. b | V = a. c | V = b. ergo W(&c).", 4321, 1 },
        { "Die Quelle ändert sich dazwischen",
            "a | V = *z. z/f[0] = 9. b | V = a. ergo W(&b) + W(z).", 8650, EGAL },
        { "Das Ziel ändert sich, die Quelle nicht",
            "a | V = *z. b | V = a. b/f[0] = 9. ergo W(&a) + W(&b).", 8650, EGAL },
        { "Der Zwischenplatz wird danach noch gelesen",
            "a | V = *z. b | V = a. a/f[n - 6] = 8. ergo W(&b) * 10 + W(&a).", 47591, EGAL },
        { "Das Ziel stand schon vorher in Gebrauch",
            "b | V = { /f = { 0; 0; 0; 5 } }. s | G64 = W(&b). a | V = *z. a/f[n - 5] = 0. b = a. ergo s + W(&b).", 9021, EGAL },
        { "Nur ein Weg kopiert",
            "a | V = *z. b | V. wenn n > 9 { b = a. } ergo W(&b) + W(&a).", 4321, EGAL },
        { "Nur ein Weg kopiert, und den Zwischenplatz braucht danach niemand",
            "a | V = *z. a/f[n - 6] = 7. b | V. wenn n > 9 { b = a. } ergo W(&b) + 1.", 1, EGAL },
        { "Beide leben nach der Kopie weiter",
            "a | V = *z. a/f[n - 6] = 7. b | V = a. a/f[n - 7] = 8. ergo W(&b) * 10 + W(&a).", 48088, EGAL },
        { "Erst das Ziel, dann wieder der Zwischenplatz",
            "a | V = *z. a/f[n - 6] = 7. b | V = a. b/f[n - 7] = 8. s | G64 = W(&b). ergo s * 10 + W(&a).", 48151, EGAL },
        { "Der gemeinsame Platz genügt",
            "a | V = *z. a/f[n - 6] = 7. b | V = a. b/f[n - 7] = 8. ergo W(&b).", 4378, 1 },
        { "Ein Platz aus einer Schleife ist in der nächsten Runde leer",
            "b | V. für i | 0..3 { a | V. wenn i == 1 { a/f[n - 7] = 3. } wenn i == 2 { b = a. } } ergo W(&b) + 1.", 1, EGAL },
        { "Hin und her in einer Schleife",
            "a | V = *z. b | V. für i | 0..3 { b = a. a/f[0] = b/f[1]. a/f[1] = b/f[0]. } ergo W(&a) * 10 + W(&b) % 10.", 43121, EGAL },
        { "In jeder Runde ein leerer Platz",
            "s | G64 = 0. für i | 0..3 { a | V. wenn i == 1 { a = *z. } b | V = a. s += W(&b). } ergo s.", 4321, EGAL },
        { "Die Adresse ging vorher weiter",
            "a | V = *z. y | *V = Merke(&a). b | V = a. y/f[0] = 6. ergo W(&b) * 10 + W(y) % 10.", 43216, EGAL },
        { "Kopie aus einem leeren Platz",
            "a | V. b | V = *z. b = a. ergo W(&b) + 1.", 1, 1 },
        { "Ein Teil der Kopie",
            "a | D = { /l = *z; /r = { /f = { 8; 0; 0; 0 } } }. b | V = a/r. c | V = a/l. ergo W(&b) + W(&c).", 4329, EGAL },
        { "Mehrere Ergebnisse, mehrere Stellen",
            "a; f |= Teil(z; n). b; g |= Teil(z; n - 7). ergo W(&a) + H(f) * 3 + W(&b) + H(g).", 5338, EGAL },
        { "Ein Ergebnis wird gleich weitergereicht",
            "a; f |= Weiter(z; n). ergo W(&a) + H(f).", 4421, EGAL },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
        for (size_t k = 0; k < sizeof(stufen) / sizeof(stufen[0]); ++k)
        {
            BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
            SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
            char quelle[2560];
            snprintf(quelle, sizeof(quelle),
                "V || schablone { f | [4]G64. }\n"
                "D || schablone { l | V. r | V. }\n"
                "F || variante { Gut. Schlecht | G64. Platz | V. }\n"
                "W || (v | *V) -> G64 { s | G64 = 0. für i | 0..4 { s = s * 10 + v/f[3 - i]. } ergo s. }\n"
                "H || (f | F) -> G64 { ergo weiche f { /Gut => 0. /Schlecht(x) => x. /Platz(p) => p/f[0]. }. }\n"
                "Merke || (v | *V) -> *V { wenn v/f[0] > 99 { ergo Merke(v). } ergo v. }\n"
                "Teil || (z | *V; n | G64) -> (V; F)\n"
                "{\n"
                "    wenn n == 0 { ergo { /f = { 1; 0; 0; 1 } }; /Gut. }\n"
                "    wenn n < 0 { ergo *z; /Platz(*z). }\n"
                "    v | V = *z. v/f[0] = v/f[0] + 1. ergo v; /Schlecht(n - 2).\n"
                "}\n"
                "Weiter || (z | *V; n | G64) -> (V; F)\n"
                "{\n"
                "    v; f |= Teil(z; n). wenn H(f) == 0 { ergo v; f. }\n"
                "    w | V = v. w/f[0] = 1. ergo w; /Schlecht(100).\n"
                "}\n"
                "P || (z | *V; n | G64; t | G32) -> G64\n"
                "{\n"
                "    wenn t > 0 { ergo P(z; n; t - 1). }\n"
                "    %s\n"
                "}\n"
                "Ausführen || () -> G32 { v | V = { /f = { 1; 2; 3; 4 } }. ergo G32(P(&v; 7; 1)). }\n",
                fälle[i].rumpf);
            SPF_diagnostik_t* diag = NULL;
            SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelle, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
            TEST_ANNAHME_IST_NICHT_NULL(modul, fälle[i].name);
            TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, stufen[k], diag, NULL), fälle[i].name);
            SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
            TEST_ANNAHME(erg.erfolgreich, fälle[i].name);
            TEST_ANNAHME_GL_G32(fälle[i].soll, (g32)erg.rückgabe_ganz, fälle[i].name);
            if (stufen[k] == SPF_OPT_STUFE_O2 && fälle[i].höchstens != EGAL)
            {
                TEST_ANNAHME(qs_opt_zähle_op(spf_ir_routine_suchen(modul, bis_text("P")), SPF_IR_OP_KOPIEREN) <= fälle[i].höchstens,
                    fälle[i].name);
            }
            bis_speicher_scratch_zerstören(&sp);
        }
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_leere_plätze_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;
    // N liest den ganzen Platz über seine Adresse: a + b * 10 + c * 100. `n` ist 7. `schreiben`: SPEICHERN in P mit -O2
    static const struct { char* name; const char* rumpf; g32 soll; g32 schreiben; } fälle[] = {
        { "Der Rest bleibt leer, also steht dort schon 0", "d | D. d/a = 0. d/b = n. ergo N(&d).", 70, 1 },
        { "Ganz beschrieben: Das Nullen wäre teurer", "d | D. d/a = 0. d/b = n. d/c = 2. ergo N(&d).", 270, 3 },
        { "Dort steht schon etwas", "d | D. d/a = n. d/a = 0. ergo N(&d).", 0, 2 },
        { "Erst 0, dann etwas", "d | D. d/a = 0. d/a = n. ergo N(&d).", 7, 1 },
        { "Nach dem Lesen kann dort etwas stehen", "d | D. s | G64 = N(&d). d/b = n. s += N(&d). d/b = 0. ergo s * 10 + N(&d).", 700, 2 },
        { "Ein Platz aus der Hand", "d | D. z | *D = Setze(&d; n). d/a = 0. ergo N(z).", 70, 1 },
        { "Wohin der Index zeigte, ist offen", "e | E. e/w[n - 7] = 5. e/w[0] = 0. e/w[1] = 2. ergo L(&e).", 20, 3 },
        { "Nicht in fremden Speicher", "z/a = 0. z/b = n. ergo N(z).", 370, 2 },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
        for (size_t k = 0; k < sizeof(stufen) / sizeof(stufen[0]); ++k)
        {
            BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
            SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
            char quelle[1024];
            snprintf(quelle, sizeof(quelle),
                "D || schablone { a | G64. b | G64. c | G64. }\n"
                "N || (d | *D) -> G64 { wenn d/a > 99 { ergo N(d). } ergo d/a + d/b * 10 + d/c * 100. }\n"
                "E || schablone { w | [3]G64. }\n"
                "L || (e | *E) -> G64 { wenn e/w[0] > 99 { ergo L(e). } ergo e/w[0] + e/w[1] * 10 + e/w[2] * 100. }\n"
                "Setze || (d | *D; n | G64) -> *D { wenn n > 99 { ergo Setze(d; n - 1). } d/a = n. d/b = n. ergo d. }\n"
                "P || (z | *D; n | G64; t | G32) -> G64\n"
                "{\n"
                "    wenn t > 0 { ergo P(z; n; t - 1). }\n"
                "    %s\n"
                "}\n"
                "Ausführen || () -> G32 { d | D = { /a = 1; /b = 2; /c = 3 }. ergo G32(P(&d; 7; 1)). }\n",
                fälle[i].rumpf);
            SPF_diagnostik_t* diag = NULL;
            SPF_ir_modul_t* modul = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelle, SPF_SICHERHEIT_RELEASE_SCHNELL, &diag);
            TEST_ANNAHME_IST_NICHT_NULL(modul, fälle[i].name);
            TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, modul, stufen[k], diag, NULL), fälle[i].name);
            SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, modul, diag);
            TEST_ANNAHME(erg.erfolgreich, fälle[i].name);
            TEST_ANNAHME_GL_G32(fälle[i].soll, (g32)erg.rückgabe_ganz, fälle[i].name);
            if (stufen[k] == SPF_OPT_STUFE_O2)
            {
                TEST_ANNAHME_GL_G32(fälle[i].schreiben,
                    qs_opt_zähle_op(spf_ir_routine_suchen(modul, bis_text("P")), SPF_IR_OP_SPEICHERN), fälle[i].name);
            }
            bis_speicher_scratch_zerstören(&sp);
        }
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
opt_prüfer_e2e_parität_o0_bis_os_prüfen(SPF_schöpfer_t* basis_schöpfer, Opt_Prüfer* prüfer)
{
    (void)basis_schöpfer;
    (void)prüfer;

    const char* quelltext =
        "Form || variante(N8) { Leer = 0. Wert | G32. Paar | (G32; G32). }\n"
        "Skaliere || (v | G32; f | G32) -> G32 { ergo v * f. }\n"
        "Auswerten || (f | Form) -> G32\n"
        "{\n"
        "    ergo weiche f\n"
        "    {\n"
        "        /Leer => 0.\n"
        "        /Wert(x) => Skaliere(x; 3).\n"
        "        /Paar(a; b) => Skaliere(a + b; 2).\n"
        "    }.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    summe | G32 = 0.\n"
        "    für i | 1..=5\n"
        "    {\n"
        "        wenn i % 2 == 0\n"
        "        {\n"
        "            summe += Auswerten(/Paar(i; i + 1)).\n"
        "        }\n"
        "        sonst\n"
        "        {\n"
        "            summe += Auswerten(/Wert(i)).\n"
        "        }\n"
        "    }\n"
        "    ergo summe.\n"
        "}\n";

    SPF_opt_stufe_e stufen[4] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O1, SPF_OPT_STUFE_O2, SPF_OPT_STUFE_OS };
    SPF_sicherheits_modus_e modi[4] = {
        SPF_SICHERHEIT_DEBUG,
        SPF_SICHERHEIT_RELEASE_SICHER,
        SPF_SICHERHEIT_RELEASE_SCHNELL,
        SPF_SICHERHEIT_RELEASE_KLEIN,
    };

    g64 referenz = 0;
    for (g32 k = 0; k < 4; ++k)
    {
        BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(256));
        SPF_schöpfer_t schöpfer = spf_schöpfer(&sp, &sp, bis_bs());
        SPF_diagnostik_t* diag = NULL;

        SPF_ir_modul_t* m = qs_opt_quelle_zu_ir(&sp, &schöpfer, quelltext, modi[k], &diag);
        TEST_ANNAHME_IST_NICHT_NULL(m, "IR-Generierung fuer Paritaetstest fehlgeschlagen");
        TEST_ANNAHME(spf_opt_modul_ausführen(&sp, &schöpfer, m, stufen[k], diag, NULL), "Optimierung fuer Paritaetstest fehlgeschlagen");

        SPF_backend_ergebnis_t erg = qs_opt_vm_ausführen(&sp, m, diag);
        TEST_ANNAHME(erg.erfolgreich, "Ausfuehrung im Paritaetstest fehlgeschlagen");
        if (k == 0)
        {
            referenz = erg.rückgabe_ganz;
            // i=1: 3, i=2: (2+3)*2=10, i=3: 9, i=4: (4+5)*2=18, i=5: 15 -> 55
            TEST_ANNAHME_GL_G32(55, referenz, "O0-Referenzwert muss 55 sein");
        }
        else
        {
            TEST_ANNAHME_GL_G32(referenz, erg.rückgabe_ganz, "Optimierungsstufe muss exakt denselben Wert liefern wie -O0");
        }

        bis_speicher_scratch_zerstören(&sp);
    }

    return prüfung_ergebnis_erfolg();
}
