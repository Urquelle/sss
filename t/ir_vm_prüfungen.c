#include "ir_vm_prüfungen.h"

#include "spf/backend.h"
#include "spf/comptime.h"
#include "spf/ir.h"
#include "spf/lexer.h"
#include "spf/repl.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/zone.h"

#include <math.h>
#include <string.h>

typedef struct QS_e2e_ergebnis_t QS_e2e_ergebnis_t;
struct QS_e2e_ergebnis_t
{
    w32 kompilierung_ok;
    g32 diagnose_anzahl;
    SPF_ir_modul_t* ir_modul;
    SPF_backend_ergebnis_t vm_ergebnis;
    BIS_text_t ausgabe_text;
};

static QS_e2e_ergebnis_t
qs_e2e_ausführen(SPF_schöpfer_t* schöpfer, const char* dateiname, const char* quelltext, n64 max_schritte)
{
    QS_e2e_ergebnis_t erg = {0};
    BIS_speicher_t* sp = schöpfer->pspeicher;

    SPF_diagnostik_t* diag = spf_diagnostik(sp);

    SPF_lexer_t* lexer = spf_lexer(sp, bis_text((char*)dateiname), bis_text((char*)quelltext));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(sp, diag, &lexer->diagnostik);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text((char*)dateiname), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);

    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    sem_system_zone_init(sp, system);
    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), system);

    SEM_t* sem = sem_neu(sp, asb, system, global);
    sem_starten(schöpfer, sem, true);
    spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);

    if (spf_diagnostik_hat_meldungen(*diag))
    {
        erg.kompilierung_ok = false;
        erg.diagnose_anzahl = bis_feld_anzahl(diag->meldungen);
        return erg;
    }

    SPF_ausgabe_puffer_t puffer = {0};
    bis_sf_init(&puffer);

    SPF_comptime_optionen_t ct_opt = {
        .max_schritte = max_schritte > 0 ? max_schritte : SPF_COMPTIME_STANDARD_FUEL,
        .ausgabe = NULL,
        .ausgabe_puffer = &puffer,
    };
    if (!spf_comptime_ausführen(sp, schöpfer, asb, sem, ct_opt))
    {
        spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);
        erg.kompilierung_ok = false;
        erg.diagnose_anzahl = bis_feld_anzahl(diag->meldungen);
        return erg;
    }

    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, schöpfer, asb, sem);
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    erg.ir_modul = modul;

    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(sp, modul, diag);
    if (artefakt == NULL)
    {
        erg.kompilierung_ok = false;
        erg.diagnose_anzahl = bis_feld_anzahl(diag->meldungen);
        return erg;
    }

    erg.kompilierung_ok = true;
    erg.diagnose_anzahl = 0;

    SPF_backend_optionen_t vm_opt = {
        .max_schritte = max_schritte,
        .speicher_größe = 0,
        .ausgabe = NULL,
        .ausgabe_puffer = &puffer,
    };
    erg.vm_ergebnis = vm.Ausführen(sp, artefakt, bis_text("Ausführen"), vm_opt);

    n64 p_len = bis_sf_anzahl(&puffer);
    char* text_buf = (char*)sp->Anfordern(sp, (g64)p_len + 1);
    for (n64 i = 0; i < p_len; ++i)
    {
        text_buf[i] = bis_sf_wert(&puffer, i);
    }
    text_buf[p_len] = '\0';
    erg.ausgabe_text = bis_text(text_buf);

    return erg;
}

IR_VM_Prüfer
ir_vm_prüfer(void)
{
    IR_VM_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

static void
ir_vm_prüfer_ausführen(
    SPF_schöpfer_t* schöpfer,
    IR_VM_Prüfer* prüfer,
    BIS_text_t name,
    IR_VM_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
ir_vm_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer, FILE* ausgabe)
{
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("IR Verifier gültig & Fehlererkennung"), ir_vm_prüfer_verifier_gültig_und_fehler_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Arithmetik, Dezimalzahlen & Zuweisungsops"), ir_vm_prüfer_arithmetik_und_dezimal_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Short-Circuit Logik (∧, ∨, ¬)"), ir_vm_prüfer_short_circuit_logik_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Kontrollfluss, Für, Solange & Weiche"), ir_vm_prüfer_kontrollfluss_und_weiche_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Rekursion (Fakultät & Fibonacci)"), ir_vm_prüfer_rekursion_fakultät_und_fibonacci_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Schablonen, Komposita & Mutation"), ir_vm_prüfer_schablonen_kompositum_und_mutation_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Arrays, Index & Zeiger (& / *)"), ir_vm_prüfer_arrays_und_zeiger_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E final (Defer) LIFO-Ausführung"), ir_vm_prüfer_final_defer_lifo_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Modulübergreifender Funktionsaufruf"), ir_vm_prüfer_modul_übergreifend_ausführen_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Compile-Time Execution (#!) & Fuel"), ir_vm_prüfer_comptime_ausführen_und_fuel_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E VM Laufzeit-Sicherheit (Div0 & Fuel)"), ir_vm_prüfer_laufzeit_sicherheit_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E REPL Sitzung, Befehle & Fehler-Reset"), ir_vm_prüfer_repl_sitzung_und_fehler_reset_prüfen, ausgabe);
}

Prüfung_Ergebnis
ir_vm_prüfer_verifier_gültig_und_fehler_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    BIS_speicher_t* sp = schöpfer->pspeicher;

    // 1. Gueltige Routine
    SPF_ir_modul_t* m1 = spf_ir_modul_erstellen(sp);
    spf_ir_modul_init(sp, m1);
    SPF_ir_routine_t* r1 = spf_ir_routine_hinzufügen(sp, m1, bis_text("Ok"), SPF_IR_TYP_G32);
    SPF_ir_block_t* b1 = spf_ir_block_hinzufügen(sp, r1, bis_text("einstieg"));
    g32 v0 = spf_ir_wert_neu(sp, r1, SPF_IR_TYP_G32);
    spf_ir_anweisung_anfügen(sp, r1, b1->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = v0,
        .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG, .ganz_wert = 42
    });
    spf_ir_anweisung_anfügen(sp, r1, b1->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_RÜCKGABE, .typ = SPF_IR_TYP_EINHEIT, .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = v0, .op2 = SPF_IR_WERT_UNGÜLTIG
    });
    SPF_diagnostik_t* d1 = spf_diagnostik(sp);
    TEST_ANNAHME_GL_G32(1, spf_ir_modul_prüfen(sp, m1, d1), "Gültiges IR-Modul muss Verifier bestehen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(d1->meldungen), "Gültiges Modul darf keine Verifier-Fehler melden");

    // 2. Fehlerhaftes Modul: fehlender Terminator + ungueltiges Sprungziel
    SPF_ir_modul_t* m2 = spf_ir_modul_erstellen(sp);
    spf_ir_modul_init(sp, m2);
    SPF_ir_routine_t* r2 = spf_ir_routine_hinzufügen(sp, m2, bis_text("Kaputt"), SPF_IR_TYP_EINHEIT);
    SPF_ir_block_t* b2 = spf_ir_block_hinzufügen(sp, r2, bis_text("einstieg"));
    spf_ir_anweisung_anfügen(sp, r2, b2->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_SPRUNG, .typ = SPF_IR_TYP_EINHEIT, .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG, .block_dann = 99
    });
    SPF_diagnostik_t* d2 = spf_diagnostik(sp);
    TEST_ANNAHME_GL_G32(0, spf_ir_modul_prüfen(sp, m2, d2), "Ungültiges Sprungziel muss vom Verifier abgelehnt werden");
    TEST_ANNAHME(bis_feld_anzahl(d2->meldungen) >= 1, "Verifier muss Fehlermeldung schreiben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_arithmetik_und_dezimal_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    QS_e2e_ergebnis_t e1 = qs_e2e_ausführen(schöpfer, "arith.sss",
        "Ausführen || () -> g32 {\n"
        "    x | g32 = (2 + 3) * 4 - 6 : 2.\n"
        "    x += 5.\n"
        "    x -= 2.\n"
        "    x *= 3.\n"
        "    x := 5.\n"
        "    r | g32 = x % 7.\n"
        "    ergo x * 10 + r.\n"
        "}\n",
        0);
    // (2+3)*4 - 3 = 17; +5=22; -2=20; *3=60; :5=12; r=12%7=5 -> 125
    TEST_ANNAHME_GL_G32(1, e1.kompilierung_ok, "Arithmetik-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e1.vm_ergebnis.erfolgreich, "Arithmetik-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(125, (g32)e1.vm_ergebnis.rückgabe_ganz, "Falsches Arithmetik-Ergebnis");

    QS_e2e_ergebnis_t e2 = qs_e2e_ausführen(schöpfer, "dezimal.sss",
        "Ausführen || () -> d64 {\n"
        "    a | d64 = 1,5.\n"
        "    b | d64 = 2,25.\n"
        "    c | d64 = (a + b) * 2,0.\n"
        "    wenn c > 7,0 {\n"
        "        ergo c.\n"
        "    }\n"
        "    ergo 0,0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e2.kompilierung_ok, "Dezimal-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e2.vm_ergebnis.erfolgreich, "Dezimal-Ausführung fehlgeschlagen");
    TEST_ANNAHME(fabs(e2.vm_ergebnis.rückgabe_dezimal - 7.5) < 0.0001, "Falsches Dezimal-Ergebnis (erwartet 7.5)");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_short_circuit_logik_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    // Wenn Short-Circuit nicht funktionieren wuerde, wuerde (1 : 0) einen VM-Divisionsfehler ausloesen!
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "logik.sss",
        "Ausführen || () -> g32 {\n"
        "    a | bool = unwahr ∧ (1 : 0 == 0).\n"
        "    b | bool = wahr ∨ (1 : 0 == 0).\n"
        "    c | bool = ¬a ∧ b.\n"
        "    wenn c {\n"
        "        ergo 1.\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Logik-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Short-Circuit fehlgeschlagen (rechte Seite wurde ausgewertet!)");
    TEST_ANNAHME_GL_G32(1, (g32)e.vm_ergebnis.rückgabe_ganz, "Logik-Ergebnis muss 1 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_kontrollfluss_und_weiche_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "fluss.sss",
        "Farbe || option { Rot. Grün. Blau. }\n"
        "Ausführen || () -> g32 {\n"
        "    summe | g32 = 0.\n"
        "    für i | 1..10 {\n"
        "        wenn i == 5 { weiter. }\n"
        "        wenn i == 9 { raus. }\n"
        "        summe += i.\n"
        "    }\n"
        "    k | g32 = 0.\n"
        "    solange k < 3 {\n"
        "        k += 1.\n"
        "        summe += 10.\n"
        "    }\n"
        "    f | Farbe = Farbe/Grün.\n"
        "    weiche f {\n"
        "        Farbe/Rot => summe += 100.\n"
        "        Farbe/Grün => summe += 200.\n"
        "        Farbe/Blau => summe += 300.\n"
        "    }\n"
        "    ergo summe.\n"
        "}\n",
        0);
    // 1+2+3+4+6+7+8 = 31; +30 = 61; +200 = 261
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Kontrollfluss-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Kontrollfluss-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(261, (g32)e.vm_ergebnis.rückgabe_ganz, "Kontrollfluss/Weiche Ergebnis muss 261 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_rekursion_fakultät_und_fibonacci_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "rekursion.sss",
        "Ausführen || () -> g32 {\n"
        "    f | g32 = Fakultät(6).\n"
        "    g | g32 = Fib(10).\n"
        "    ergo f + g.\n"
        "}\n"
        "Fakultät || (n | g32) -> g32 {\n"
        "    wenn n <= 1 { ergo 1. }\n"
        "    ergo n * Fakultät(n - 1).\n"
        "}\n"
        "Fib || (n | g32) -> g32 {\n"
        "    wenn n <= 1 { ergo n. }\n"
        "    ergo Fib(n - 1) + Fib(n - 2).\n"
        "}\n",
        0);
    // 6! = 720, Fib(10) = 55 -> 775
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Rekursion-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Rekursion-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(775, (g32)e.vm_ergebnis.rückgabe_ganz, "720 + 55 muss 775 ergeben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_schablonen_kompositum_und_mutation_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "schablone.sss",
        "Punkt || schablone {\n"
        "    x | g8.\n"
        "    y | g64.\n"
        "    z | g32.\n"
        "}\n"
        "Ausführen || () -> g64 {\n"
        "    p | Punkt = { /x = 5; /y = 100; /z = 20 }.\n"
        "    p/z += 7.\n"
        "    q | Punkt = p.\n"
        "    q/x = 10.\n"
        "    ergo p/x + q/x + q/z + p/y.\n"
        "}\n",
        0);
    // p/x=5 (unveraendert durch Kopie q!), q/x=10, q/z=27, p/y=100 -> 142
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Schablone-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Schablone-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(142, (g32)e.vm_ergebnis.rückgabe_ganz, "Schablonen-Kopie & Alignment Ergebnis muss 142 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_arrays_und_zeiger_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "arrays.sss",
        "Ausführen || () -> g32 {\n"
        "    a | [5]g32.\n"
        "    für i | 0..4 {\n"
        "        a[i] = (i + 1) * 10.\n"
        "    }\n"
        "    summe | g32 = 0.\n"
        "    für i | 0..4 {\n"
        "        summe += a[i].\n"
        "    }\n"
        "    z | *g32 = &summe.\n"
        "    *z = *z + 5.\n"
        "    ergo summe.\n"
        "}\n",
        0);
    // 10+20+30+40+50 = 150, +5 via Zeiger = 155
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Arrays/Zeiger-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Arrays/Zeiger-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(155, (g32)e.vm_ergebnis.rückgabe_ganz, "Arrays/Zeiger Ergebnis muss 155 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_final_defer_lifo_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "final.sss",
        "Ausführen || () -> g32 {\n"
        "    final #ausgabe »eins«\n"
        "    final #ausgabe »zwei«\n"
        "    #ausgabe »rumpf«\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "final-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "final-Ausführung fehlgeschlagen");
    TEST_ANNAHME(bis_text_ist_gleich(e.ausgabe_text, bis_text("rumpf\nzwei\neins\n")),
        "final muss in LIFO-Reihenfolge vor ergo laufen (erwartet: rumpf, zwei, eins)");

    return prüfung_ergebnis_erfolg();
}

static w32
qs_e2e_modul_vfs_lesen(BIS_text_t dateiname, BIS_datei_t* erg)
{
    if (bis_text_ist_gleich(dateiname, bis_text("e2e/mathe.sss")))
    {
        erg->name = dateiname;
        erg->inhalt = bis_text("Quadrat || (n | g32) -> g32 { ergo n * n. }\n");
        erg->größe = erg->inhalt.größe;
        return true;
    }
    return false;
}

Prüfung_Ergebnis
ir_vm_prüfer_modul_übergreifend_ausführen_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiEinlesen = qs_e2e_modul_vfs_lesen;
    SPF_schöpfer_t lokal = spf_schöpfer(schöpfer->pspeicher, schöpfer->pspeicher, bs);

    QS_e2e_ergebnis_t e = qs_e2e_ausführen(&lokal, "e2e/app.sss",
        "M || #import »mathe.sss«.\n"
        "Ausführen || () -> g32 {\n"
        "    ergo M/Quadrat(7).\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Modul-E2E-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Modul-E2E-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(49, (g32)e.vm_ergebnis.rückgabe_ganz, "M/Quadrat(7) muss 49 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_comptime_ausführen_und_fuel_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    // 1. #! Fakultät(5) wird zur Compile-Zeit zu Konstante 120 gefaltet!
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "comptime.sss",
        "Fakultät || (n | g32) -> g32 {\n"
        "    wenn n <= 1 { ergo 1. }\n"
        "    ergo n * Fakultät(n - 1).\n"
        "}\n"
        "Ausführen || () -> g32 {\n"
        "    v | g32 = #! Fakultät(5).\n"
        "    ergo v + 3.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Comptime-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Comptime-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(123, (g32)e.vm_ergebnis.rückgabe_ganz, "#! Fakultät(5) + 3 muss 123 ergeben");

    // Verifiziere dass in Ausführen KEIN AUFRUF mehr vorkommt (echte Compile-Time-Faltung!)
    SPF_ir_routine_t* haupt = spf_ir_routine_suchen(e.ir_modul, bis_text("Ausführen"));
    TEST_ANNAHME_IST_NICHT_NULL(haupt, "Hauptroutine im IR fehlt");
    w32 hat_aufruf = false;
    w32 hat_konst_120 = false;
    for (n64 bi = 0; bi < bis_sf_anzahl(&haupt->blöcke); ++bi)
    {
        SPF_ir_block_t* blk = bis_sf_element(&haupt->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&blk->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* anw = bis_sf_element(&blk->anweisungen, ai);
            if (anw->op == SPF_IR_OP_AUFRUF) hat_aufruf = true;
            if (anw->op == SPF_IR_OP_KONST_GANZ && anw->ganz_wert == 120) hat_konst_120 = true;
        }
    }
    TEST_ANNAHME_GL_G32(0, hat_aufruf, "#! Fakultät(5) darf zur Laufzeit keinen Aufruf mehr enthalten");
    TEST_ANNAHME_GL_G32(1, hat_konst_120, "#! Fakultät(5) muss als Konstante 120 in der IR stehen");

    // 2. Endlosschleife in #! wird durch Fuel-Limit sauber abgebrochen (kein Haenger!)
    QS_e2e_ergebnis_t e_endlos = qs_e2e_ausführen(schöpfer, "comptime_fuel.sss",
        "Endlos || () -> g32 {\n"
        "    solange wahr { }\n"
        "    ergo 0.\n"
        "}\n"
        "Ausführen || () -> g32 {\n"
        "    x | g32 = #! Endlos().\n"
        "    ergo x.\n"
        "}\n",
        500);
    TEST_ANNAHME_GL_G32(0, e_endlos.kompilierung_ok, "Endlosschleife in #! muss per Fuel-Limit abgebrochen werden");
    TEST_ANNAHME(e_endlos.diagnose_anzahl >= 1, "Fuel-Überschreitung in #! muss Diagnose melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_laufzeit_sicherheit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    // 1. Division durch Null -> sauberer Laufzeitfehler statt SIGFPE
    QS_e2e_ergebnis_t e1 = qs_e2e_ausführen(schöpfer, "div0.sss",
        "Ausführen || () -> g32 {\n"
        "    a | g32 = 10.\n"
        "    b | g32 = 0.\n"
        "    ergo a : b.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e1.kompilierung_ok, "Div0-Programm muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e1.vm_ergebnis.erfolgreich, "Division durch 0 muss Laufzeitfehler liefern");

    // 2. Endlosschleife mit Fuel-Limit
    QS_e2e_ergebnis_t e2 = qs_e2e_ausführen(schöpfer, "fuel.sss",
        "Ausführen || () -> g32 {\n"
        "    solange wahr { }\n"
        "    ergo 0.\n"
        "}\n",
        1000);
    TEST_ANNAHME_GL_G32(1, e2.kompilierung_ok, "Fuel-Programm muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e2.vm_ergebnis.erfolgreich, "Endlosschleife muss durch Fuel abgebrochen werden");
    TEST_ANNAHME(e2.vm_ergebnis.schritte_ausgeführt >= 1000, "Schrittzähler muss Fuel-Limit erreicht haben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_repl_sitzung_und_fehler_reset_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    BIS_speicher_t repl_ps = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t repl_fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    SPF_repl_t* repl = spf_repl_erstellen(&repl_ps);
    spf_repl_init(&repl_ps, &repl_fs, bis_bs(), repl);

    SPF_ausgabe_puffer_t puf = {0};
    bis_sf_init(&puf);

    // 1. Variable & Routine definieren
    SPF_repl_ergebnis_t r1 = spf_repl_zeile_ausführen(repl, bis_text("x | g32 = 10."), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r1.erfolgreich, "REPL Variable-Deklaration fehlgeschlagen");

    SPF_repl_ergebnis_t r2 = spf_repl_zeile_ausführen(repl, bis_text("MalDrei || (a | g32) -> g32 { ergo a * 3. }"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r2.erfolgreich, "REPL Routine-Deklaration fehlgeschlagen");

    // 2. Direkter Ausdruck -> gibt 32 aus
    bis_sf_leeren(&puf);
    SPF_repl_ergebnis_t r3 = spf_repl_zeile_ausführen(repl, bis_text("MalDrei(x) + 2"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r3.erfolgreich, "REPL Ausdrucks-Auswertung fehlgeschlagen");
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "32\n"), "REPL Ausdruck muss '32\\n' ausgeben");

    // 3. Fehlerhafte Zeile -> darf Verlauf NICHT vergiften!
    SPF_repl_ergebnis_t r4 = spf_repl_zeile_ausführen(repl, bis_text("x = »kaputt«."), NULL, NULL);
    TEST_ANNAHME_GL_G32(0, r4.erfolgreich, "Fehlerhafte REPL-Zeile muss fehlschlagen");

    // 4. Naechste Zeile laeuft wieder sauber auf unverdorbenem Zustand!
    bis_sf_leeren(&puf);
    SPF_repl_ergebnis_t r5 = spf_repl_zeile_ausführen(repl, bis_text("MalDrei(x)"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r5.erfolgreich, "REPL muss nach Fehler sauber weiterarbeiten");
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "30\n"), "REPL muss nach Fehler-Reset '30\\n' ausgeben");

    // 5. :leeren und :ende
    SPF_repl_ergebnis_t r6 = spf_repl_zeile_ausführen(repl, bis_text(":leeren"), NULL, NULL);
    TEST_ANNAHME_GL_G32(1, r6.erfolgreich, ":leeren fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&repl->verlauf), "Verlauf muss nach :leeren leer sein");

    SPF_repl_ergebnis_t r7 = spf_repl_zeile_ausführen(repl, bis_text(":ende"), NULL, NULL);
    TEST_ANNAHME_GL_G32(1, r7.beenden, ":ende muss beenden=true setzen");

    bis_speicher_arena_zerstören(&repl_fs);
    bis_speicher_arena_zerstören(&repl_ps);
    return prüfung_ergebnis_erfolg();
}
