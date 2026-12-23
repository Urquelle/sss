#include "syntax_prüfungen.h"

#include "bis/feld.h"
#include "spf/asb.h"
#include "makros.h"

#include <math.h>

Syntax_Prüfer
syntax_prüfer()
{
    Syntax_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

BIS_Feld(SPF_glied_t)
syntax_prüfer_lex(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    SPF_lexer_t* lexer = spf_lexer(schöpfer->fspeicher, bis_text("test.txt"), eingabe);

    BIS_Feld(SPF_glied_t) erg = spf_lexer_starten(schöpfer, lexer, 0);

    return erg;
}

SYN_knoten_t*
syntax_prüfer_ausdruck_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = syntax_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.txt"), glieder);
    SYN_knoten_t* erg = spf_syn_ausdruck_einlesen(schöpfer->fspeicher, syntax);
    TEST_ANNAHME_NULL(erg->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG, FEHLER_PARSEN_AUSDRUCK);

    return erg;
}

SYN_knoten_t*
syntax_prüfer_anweisung_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = syntax_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.txt"), glieder);
    SYN_knoten_t* erg = spf_syn_anweisung_einlesen(schöpfer->fspeicher, syntax);
    TEST_ANNAHME_NULL(erg->art != AST_KNOTEN_ANWEISUNG_UNGÜLTIG, FEHLER_PARSEN_ANWEISUNG);
    TEST_ANNAHME_GL_G32_NULL(SPF_GLIED_ENDE, spf_syn_glied(syntax, 0)->art, "Falsches Glied");

    return erg;
}

SYN_knoten_t*
syntax_prüfer_spezifizierung_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = syntax_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.txt"), glieder);
    SYN_knoten_t* erg = spf_syn_spezifizierung_einlesen(schöpfer->fspeicher, syntax);
    TEST_ANNAHME_NULL(erg->art != AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, FEHLER_PARSEN_SPEZIFIZIERUNG);

    return erg;
}

void
syntax_prüfer_ausdruck_aufräumen(SYN_knoten_t* ausdruck)
{
    (void)ausdruck;
    //
}

void
syntax_prüfer_anweisung_aufräumen(SYN_knoten_t* anweisung)
{
    (void)anweisung;
    //
}

void
syntax_prüfer_spezifizierung_aufräumen(SYN_knoten_t* spezifizierung)
{
    (void)spezifizierung;
    //
}

void
syntax_prüfer_glieder_aufräumen(BIS_Feld(SPF_glied_t)* glieder)
{
    bis_feld_leeren(glieder);
}

void
syntax_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer, BIS_text_t name, Syntax_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Prüfung_Ergebnis
syntax_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("13"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(13, ausdruck->ganzzahl.wert, "Falscher Ganzzahlwert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_dezimal_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("3,14"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_DEZIMALZAHL, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    float diff = fabs(3.14f - ausdruck->dezimalzahl.wert);
    TEST_ANNAHME(diff < 0.001, "Falscher Dezimalwert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_bezeichner_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("variable"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("variable", ausdruck->bezeichner.wert.daten, "Falscher Bezeichnerwert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("»Hallo«"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_TEXT, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("Hallo", ausdruck->text.wert.daten, "Falscher Textwert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_binär_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("1 + 2"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BINÄR, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(AST_AUSDRUCK_BINÄR_ADDITION, ausdruck->binär.op, "Falscher Operator");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->binär.links->art, "Falscher linker Operantentyp");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->binär.rechts->art, "Falscher rechter Operantentyp");
    TEST_ANNAHME_GL_G32(1, ausdruck->binär.links->ausdruck->ganzzahl.wert, "Falscher linker Wert");
    TEST_ANNAHME_GL_G32(2, ausdruck->binär.rechts->ausdruck->ganzzahl.wert, "Falscher rechter Wert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_unär_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("-5"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_UNÄR, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(AST_AUSDRUCK_UNÄR_MINUS, ausdruck->unär.op, "Falscher Operator");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->unär.ausdruck->art, "Falscher Operantentyp");
    TEST_ANNAHME_GL_G32(5, ausdruck->unär.ausdruck->ausdruck->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_klammer_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("(3 + 4)"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_KLAMMER, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BINÄR, ausdruck->klammer.ausdruck->art, "Falscher innerer Ausdruckstyp");
    SYN_knoten_t* bin = ausdruck->klammer.ausdruck;
    TEST_ANNAHME_GL_G32(AST_AUSDRUCK_BINÄR_ADDITION, bin->ausdruck->binär.op, "Falscher Operator");
    SYN_knoten_t* links = bin->ausdruck->binär.links;
    SYN_knoten_t* rechts = bin->ausdruck->binär.rechts;
    TEST_ANNAHME_GL_G32(3, links->ausdruck->ganzzahl.wert, "Falscher linker Wert");
    TEST_ANNAHME_GL_G32(4, rechts->ausdruck->ganzzahl.wert, "Falscher rechter Wert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("feld[5]"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_INDEX, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    SYN_knoten_t* basis = ausdruck->index.basis;
    SYN_knoten_t* index = ausdruck->index.index;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("feld", basis->ausdruck->bezeichner.wert.daten, "Falscher Basisname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, index->art, "Falscher Indextyp");
    TEST_ANNAHME_GL_G32(5, index->ausdruck->ganzzahl.wert, "Falscher Indexwert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("objekt/eigenschaft"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    SYN_knoten_t* basis = ausdruck->eigenschaft.basis;
    SYN_knoten_t* eigenschaft = ausdruck->eigenschaft.eigenschaft;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("objekt", basis->ausdruck->bezeichner.wert.daten, "Falscher Basisname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, eigenschaft->art, "Falscher Eigenschaftstyp");
    TEST_ANNAHME_TXTGL("eigenschaft", eigenschaft->ausdruck->bezeichner.wert.daten, "Falscher Eigenschaftsname");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("routine(1; 2)"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_AUFRUF, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    SYN_knoten_t* basis = ausdruck->aufruf.basis;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("routine", basis->ausdruck->bezeichner.wert.daten, "Falscher Funktionsname");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(ausdruck->aufruf.argumente), "Falsche Anzahl an Argumenten");
    SYN_knoten_t* arg0 = bis_feld_zgr_element(ausdruck->aufruf.argumente, 0);
    SYN_knoten_t* arg1 = bis_feld_zgr_element(ausdruck->aufruf.argumente, 1);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, arg0->art, "Falscher Argumenttyp 1");
    TEST_ANNAHME_GL_G32(1, arg0->ausdruck->ganzzahl.wert, "Falscher Argumentwert 1");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, arg1->art, "Falscher Argumenttyp 2");
    TEST_ANNAHME_GL_G32(2, arg1->ausdruck->ganzzahl.wert, "Falscher Argumentwert 2");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_reihe_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("1..5"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_REIHE, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    SYN_knoten_t* min = ausdruck->reihe.min;
    SYN_knoten_t* max = ausdruck->reihe.max;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, min->art, "Falscher Min-Typ");
    TEST_ANNAHME_GL_G32(1, min->ausdruck->ganzzahl.wert, "Falscher Min-Wert");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, max->art, "Falscher Max-Typ");
    TEST_ANNAHME_GL_G32(5, max->ausdruck->ganzzahl.wert, "Falscher Max-Wert");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_import_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("#import »modul«"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_IMPORT, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("modul", ausdruck->import.dateiname.daten, "Falscher Dateiname");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_ausführen_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("#! »kommando«"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_AUSFÜHREN, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_TEXT, ausdruck->ausführen.ausdruck->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("kommando", ausdruck->ausführen.ausdruck->ausdruck->text.wert.daten, "Falscher Kommando-Text");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("{1; /feld = 2}"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_KOMPOSITUM, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t) eigenschaften = ausdruck->kompositum.eigenschaften;
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(eigenschaften), "Falsche Anzahl an Eigenschaften");

    SYN_ausdruck_kompositum_eigenschaft_t* e0 = bis_feld_zgr_element(eigenschaften, 0);
    TEST_ANNAHME_IST_NICHT_NULL(e0, "Eigenschaft darf nicht NULL sein");
    TEST_ANNAHME(!e0->ist_benamt, "Erste Eigenschaft sollte unbenannt sein");
    TEST_ANNAHME_GL_G32(1, e0->ausdruck->ausdruck->ganzzahl.wert, "Falscher Wert erste Eigenschaft");

    SYN_ausdruck_kompositum_eigenschaft_t* e1 = bis_feld_zgr_element(eigenschaften, 1);
    TEST_ANNAHME_IST_NICHT_NULL(e1, "Eigenschaft darf nicht NULL sein");
    TEST_ANNAHME(e1->ist_benamt, "Zweite Eigenschaft sollte benannt sein");
    TEST_ANNAHME_TXTGL("feld", e1->name.daten, "Falscher Name zweite Eigenschaft");
    TEST_ANNAHME_GL_G32(2, e1->ausdruck->ausdruck->ganzzahl.wert, "Falscher Wert zweite Eigenschaft");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_routine_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("(x | G32) -> G32 { ergo 51 }"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_ROUTINE, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    BIS_Feld(SYN_knoten_t) params = ausdruck->routine.parameter;
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(params), "Falsche Anzahl an Parametern");

    SYN_knoten_t* p0 = bis_feld_zgr_element(params, 0);
    Syn_Ausdruck* p0_name = bis_feld_zgr_element(p0->deklaration->namen, 0);
    BIS_text_t n0 = SynAusdr_Text(p0_name).wert;

    TEST_ANNAHME_TXTGL("x", n0.daten, "Falscher Parametername");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, ausdruck->routine.rückgabe->art, "Falscher Rückgabetyp");
    TEST_ANNAHME_TXTGL("G32", ausdruck->routine.rückgabe->spezifizierung->bezeichner.name.daten, "Falscher Rückgabe-Name");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_BLOCK, ausdruck->routine.rumpf->art, "Falscher Rumpf-Typ");

    SYN_knoten_t* rumpf = ausdruck->routine.rumpf;
    SYN_knoten_t* a0 = bis_feld_zgr_element(rumpf->anweisung->block.anweisungen, 0);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_RES, a0->art, "Falscher Rumpf-Typ");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_schablone_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("schablone { x | G32. }"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_SCHABLONE, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);

    BIS_Feld(SYN_knoten_t) eigenschaften = ausdruck->schablone.eigenschaften;
    Syn_Deklaration * e0 = bis_feld_zgr_element(eigenschaften, 0);
    BIS_text_t n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(e0->deklaration->namen, 0)).wert;

    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(eigenschaften), "Falsche Anzahl an Eigenschaften");
    TEST_ANNAHME_TXTGL("x", n0.daten, "Falscher Eigenschaftsname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, e0->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("G32", e0->deklaration->spezifizierung->spezifizierung->bezeichner.name.daten, "Falscher Typname");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_option_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("variante(N8) { Leer. Kreis | D32. Punkt | (D32; D32). Rechteck | { breite | D32. höhe | D32. }. Fehler = 404. }"));
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_VARIANTE, knoten->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck->variante.tag_typ, "Tag-Typ N8 erwartet");

    BIS_Feld(SYN_variante_eintrag_t*) einträge = ausdruck->variante.einträge;
    TEST_ANNAHME_GL_G32(5, bis_feld_anzahl(einträge), "Falsche Anzahl an Varianten");

    SYN_variante_eintrag_t* e0 = bis_feld_zgr_element(einträge, 0);
    SYN_variante_eintrag_t* e1 = bis_feld_zgr_element(einträge, 1);
    SYN_variante_eintrag_t* e2 = bis_feld_zgr_element(einträge, 2);
    SYN_variante_eintrag_t* e3 = bis_feld_zgr_element(einträge, 3);
    SYN_variante_eintrag_t* e4 = bis_feld_zgr_element(einträge, 4);

    TEST_ANNAHME_TXTGL("Leer", e0->name.daten, "Falscher Variantenname 0");
    TEST_ANNAHME_GL_G32(SYN_VARIANTE_EINTRAG_EINHEIT, e0->art, "Leer muss Einheit sein");
    TEST_ANNAHME_TXTGL("Kreis", e1->name.daten, "Falscher Variantenname 1");
    TEST_ANNAHME_GL_G32(SYN_VARIANTE_EINTRAG_EINZEL, e1->art, "Kreis muss Einzel sein");
    TEST_ANNAHME_TXTGL("Punkt", e2->name.daten, "Falscher Variantenname 2");
    TEST_ANNAHME_GL_G32(SYN_VARIANTE_EINTRAG_TUPEL, e2->art, "Punkt muss Tupel sein");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(e2->tupel_typen), "Punkt muss 2 Tupel-Typen haben");
    TEST_ANNAHME_TXTGL("Rechteck", e3->name.daten, "Falscher Variantenname 3");
    TEST_ANNAHME_GL_G32(SYN_VARIANTE_EINTRAG_FELDER, e3->art, "Rechteck muss Felder sein");
    TEST_ANNAHME_TXTGL("Fehler", e4->name.daten, "Falscher Variantenname 4");
    TEST_ANNAHME_IST_NICHT_NULL(e4->diskriminante, "Fehler muss Diskriminante haben");
    TEST_ANNAHME_GL_G32(404, e4->diskriminante->ausdruck->ganzzahl.wert, "Diskriminante muss 404 sein");
    syntax_prüfer_ausdruck_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_zuweisung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("x = 54"));
    SYN_anweisung_t* anweisung = knoten->anweisung;
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_ZUWEISUNG, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG, anweisung->zuweisung.op->art, "Falscher Zuweisungsoperator");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->zuweisung.links->art, "Falscher linker Ausdruckstyp");
    TEST_ANNAHME_TXTGL("x", anweisung->zuweisung.links->ausdruck->bezeichner.wert.daten, "Falscher Bezeichner");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, anweisung->zuweisung.rechts->art, "Falscher rechter Ausdruckstyp");
    TEST_ANNAHME_GL_G32(54, anweisung->zuweisung.rechts->ausdruck->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("wenn x { 33 } sonst { 0 }"));
    SYN_anweisung_t* anweisung = knoten->anweisung;
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_WENN, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->wenn.bedingung->art, "Falscher Bedingungstyp");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_BLOCK, anweisung->wenn.rumpf->art, "Falscher Rumpftyp");
    TEST_ANNAHME(anweisung->wenn.alternative != NULL, "Sonst-Zweig sollte vorhanden sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_BLOCK, anweisung->wenn.alternative->anweisung->wenn.rumpf->art, "Falscher Sonst-Rumpftyp");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("für i | 1..5 { x }"));
    SYN_anweisung_t* anweisung = knoten->anweisung;
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_FÜR, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->für.index->art, "Falscher Indextyp");
    TEST_ANNAHME_TXTGL("i", anweisung->für.index->ausdruck->bezeichner.wert.daten, "Falscher Indexname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_REIHE, anweisung->für.bedingung->art, "Falscher Bedingungstyp");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_BLOCK, anweisung->für.rumpf->art, "Falscher Rumpftyp");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("solange x < y { x = x + 1. }"));
    SYN_anweisung_t* anweisung = knoten->anweisung;
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_SOLANGE, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    Syn_Ausdruck* bedingung = anweisung->solange.bedingung;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BINÄR, bedingung->art, "Falscher Indextyp");

    Syn_Ausdruck* links = bedingung->ausdruck->binär.links;
    Syn_Ausdruck* rechts = bedingung->ausdruck->binär.rechts;
    TEST_ANNAHME_TXTGL("x", links->ausdruck->bezeichner.wert.daten, "Falscher Indexname");
    TEST_ANNAHME_TXTGL("y", rechts->ausdruck->bezeichner.wert.daten, "Falscher Indexname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_BLOCK, anweisung->solange.rumpf->art, "Falscher Rumpftyp");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("weiter."));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_WEITER, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("raus."));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_RAUS, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_sprung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("sprung zur_marke."));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_SPRUNG, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->sprung.markierung->art, "Falscher Indextyp");
    TEST_ANNAHME_TXTGL("zur_marke", anweisung->sprung.markierung->ausdruck->bezeichner.wert.daten, "Falscher Indexname");

    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_markierung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("<markierung1>."));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_MARKIERUNG, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_TXTGL("markierung1", anweisung->markierung.markierung.daten, "Falscher Indexname");

    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("{ x = 1. y = 2 }"));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_BLOCK, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    BIS_Feld(Syn_Anweisung) anweisungen = anweisung->block.anweisungen;
    Syn_Anweisung* a0 = bis_feld_zgr_element(anweisungen, 0);
    Syn_Anweisung* a1 = bis_feld_zgr_element(anweisungen, 1);

    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(anweisungen), "Falsche Anzahl an Anweisungen");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_ZUWEISUNG, a0->art, "Falscher Typ der ersten Anweisung");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_ZUWEISUNG, a1->art, "Falscher Typ der zweiten Anweisung");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_deklaration_variable_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("x | G32 = 43"));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_DEKLARATION, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    Syn_Deklaration* deklaration = anweisung->deklaration.deklaration;
    BIS_text_t n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(deklaration->deklaration->namen, 0)).wert;

    TEST_ANNAHME_GL_G32(AST_KNOTEN_DEKLARATION_VARIABLE, deklaration->art, "Falscher Deklarationstyp");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(deklaration->deklaration->namen), "Falsche Anzahl an Namen");
    TEST_ANNAHME_TXTGL("x", n0.daten, "Falscher Variablenname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, deklaration->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(43, deklaration->deklaration->initialisierung->ausdruck->ganzzahl.wert, "Falscher Initialisierungswert");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_deklaration_routine_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("xyz || (a| G32 = -314; b| D64; c| N32 = 15) -> G32 { ergo 10. }"));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_DEKLARATION, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    Syn_Deklaration* deklaration = anweisung->deklaration.deklaration;
    Syn_Ausdruck* ausdruck = deklaration->deklaration->routine.ausdruck;

    TEST_ANNAHME_GL_G32(AST_KNOTEN_DEKLARATION_ROUTINE, deklaration->art, "Falscher Deklarationstyp");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(deklaration->deklaration->namen), "Falsche Anzahl an Namen");

    Syn_Deklaration* p0 = bis_feld_zgr_element(ausdruck->ausdruck->routine.parameter, 0);
    BIS_text_t n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(deklaration->deklaration->namen, 0)).wert;
    BIS_text_t p0n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(p0->deklaration->namen, 0)).wert;
    TEST_ANNAHME_TXTGL("xyz", n0.daten, "Falscher Variablenname");
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(ausdruck->ausdruck->routine.parameter), "Falsche Anzahl an Parametern");
    TEST_ANNAHME_TXTGL("a", p0n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p0->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("G32", p0->deklaration->spezifizierung->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");

    Syn_Deklaration* p1 = bis_feld_zgr_element(ausdruck->ausdruck->routine.parameter, 1);
    BIS_text_t p1n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(p1->deklaration->namen, 0)).wert;
    TEST_ANNAHME_TXTGL("b", p1n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p1->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("D64", p1->deklaration->spezifizierung->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");

    Syn_Deklaration* p2 = bis_feld_zgr_element(ausdruck->ausdruck->routine.parameter, 2);
    BIS_text_t p2n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(p2->deklaration->namen, 0)).wert;
    TEST_ANNAHME_TXTGL("c", p2n0.daten, "Falscher Name des Parameters");
    Syn_Spezifizierung* spez2 = p2->deklaration->spezifizierung;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spez2->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("N32", spez2->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");

    TEST_ANNAHME_UNGL_G32(AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, ausdruck->ausdruck->routine.rückgabe->art, "Falscher Datentyp der Funktionsrückgabe");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, ausdruck->ausdruck->routine.rückgabe->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_UNGL_G32(AST_KNOTEN_ANWEISUNG_UNGÜLTIG, ausdruck->ausdruck->routine.rumpf->art, "Falscher Datentyp des Funktionsrumpfs");

    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_deklaration_funktion_signatur_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("xyz || (a| G32 = -314; b| D64; c| N32 = 15) -> G32."));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    Syn_Deklaration* deklaration = anweisung->deklaration.deklaration;
    Syn_Ausdruck* ausdruck = deklaration->deklaration->routine.ausdruck;
    BIS_text_t n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(deklaration->deklaration->namen, 0)).wert;
    Syn_Deklaration* p0 = bis_feld_zgr_element(ausdruck->ausdruck->routine.parameter, 0);
    Syn_Deklaration* p1 = bis_feld_zgr_element(ausdruck->ausdruck->routine.parameter, 1);
    Syn_Deklaration* p2 = bis_feld_zgr_element(ausdruck->ausdruck->routine.parameter, 2);
    BIS_text_t p0n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(p0->deklaration->namen, 0)).wert;
    BIS_text_t p1n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(p1->deklaration->namen, 0)).wert;
    BIS_text_t p2n0 = SynAusdr_Text((Syn_Ausdruck*)bis_feld_zgr_element(p2->deklaration->namen, 0)).wert;

    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_DEKLARATION, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_DEKLARATION_ROUTINE, deklaration->art, "Falscher Deklarationstyp");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(deklaration->deklaration->namen), "Falsche Anzahl an Namen");
    TEST_ANNAHME_TXTGL("xyz", n0.daten, "Falscher Variablenname");
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(ausdruck->ausdruck->routine.parameter), "Falsche Anzahl an Parametern");
    TEST_ANNAHME_TXTGL("a", p0n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p0->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("G32", p0->deklaration->spezifizierung->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");
    TEST_ANNAHME_TXTGL("b", p1n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p1->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("D64", p1->deklaration->spezifizierung->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");
    TEST_ANNAHME_TXTGL("c", p2n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p2->deklaration->spezifizierung->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("N32", p2->deklaration->spezifizierung->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");
    TEST_ANNAHME_UNGL_G32(AST_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, ausdruck->ausdruck->routine.rückgabe->art, "Falscher Datentyp der Funktionsrückgabe");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, ausdruck->ausdruck->routine.rückgabe->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_UNGÜLTIG, ausdruck->ausdruck->routine.rumpf->art, "Falscher Datentyp des Funktionsrumpfs");

    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("ergo 37"));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_RES, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, anweisung->res.ausdruck->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(37, anweisung->res.ausdruck->ausdruck->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_ausgabe_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("#ausgabe 42"));
    SYN_anweisung_t* anweisung = knoten->anweisung;

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_AUSGABE, knoten->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, anweisung->ausgabe.ausdruck->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(42, anweisung->ausgabe.ausdruck->ausdruck->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_anweisung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_bezeichner_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("G32"));
    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;

    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, knoten->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("G32", spezifizierung->bezeichner.name.daten, "Falscher Bezeichnername");
    syntax_prüfer_spezifizierung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("*G32"));
    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;

    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER, knoten->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->zeiger.basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("G32", spezifizierung->zeiger.basis->spezifizierung->bezeichner.name.daten, "Falscher Basisname");
    syntax_prüfer_spezifizierung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("[5]G32"));
    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;

    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_FELD, knoten->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->feld.basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("G32", spezifizierung->feld.basis->spezifizierung->bezeichner.name.daten, "Falscher Basisname");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_GANZZAHL, spezifizierung->feld.index->art, "Falscher Indextyp");
    TEST_ANNAHME_GL_G32(5, spezifizierung->feld.index->ausdruck->ganzzahl.wert, "Falscher Indexwert");
    syntax_prüfer_spezifizierung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_knoten_t* knoten = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("(G32; *u8) -> Bool"));
    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;

    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    BIS_Feld(SYN_spezifizierung_t) params = spezifizierung->routine.parameter;
    Syn_Spezifizierung* p0 = bis_feld_zgr_element(params, 0);
    Syn_Spezifizierung* p1 = bis_feld_zgr_element(params, 1);

    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE, knoten->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(params), "Falsche Anzahl an Parametern");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p0->art, "Falscher Typ des ersten Parameters");
    TEST_ANNAHME_TXTGL("G32", p0->spezifizierung->bezeichner.name.daten, "Falscher Name des ersten Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER, p1->art, "Falscher Typ des zweiten Parameters");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->routine.rückgabe->art, "Falscher Rückgabetyp");
    TEST_ANNAHME_TXTGL("Bool", spezifizierung->routine.rückgabe->spezifizierung->bezeichner.name.daten, "Falscher Rückgabename");
    syntax_prüfer_spezifizierung_aufräumen(knoten);

    return prüfung_ergebnis_erfolg();
}

static SPF_ereignis_antwort_e
qs_ereignis_test_cb(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, SPF_ereignis_t* ereignis, void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    g32* zähler = (g32*)kontext;
    if (zähler != NULL && ereignis != NULL &&
        (ereignis->art == SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN ||
         ereignis->art == SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET))
    {
        *zähler += 1;
    }
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

Prüfung_Ergebnis
syntax_prüfer_pratt_präzedenz_und_postfix_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // -a/b muss -(a/b) sein (Postfix bindet staerker als Unaer)
    SYN_knoten_t* k1 = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("-a/b"));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_UNÄR, k1->art, "-a/b muss unaerer Ausdruck aussen sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, k1->ausdruck->unär.ausdruck->art, "Operand von -a/b muss Eigenschaft sein");

    // -f() muss -(f()) sein
    SYN_knoten_t* k2 = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("-f()"));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_UNÄR, k2->art, "-f() muss unaerer Ausdruck aussen sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_AUFRUF, k2->ausdruck->unär.ausdruck->art, "Operand von -f() muss Aufruf sein");

    // Freie Postfix-Verkettung: a/b(1; 2)[0]/c
    SYN_knoten_t* k3 = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("a/b(1; 2)[0]/c"));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, k3->art, "Aeusserster Knoten muss Eigenschaft /c sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_INDEX, k3->ausdruck->eigenschaft.basis->art, "Basis von /c muss Index [0] sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_AUFRUF, k3->ausdruck->eigenschaft.basis->ausdruck->index.basis->art, "Basis von [0] muss Aufruf (1; 2) sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, k3->ausdruck->eigenschaft.basis->ausdruck->index.basis->ausdruck->aufruf.basis->art, "Basis von (1; 2) muss Eigenschaft a/b sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_logik_und_klammer_eindeutig_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // a ∨ b ∧ ¬c -> a ∨ (b ∧ (¬c))
    SYN_knoten_t* k1 = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("a ∨ b ∧ ¬c"));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BINÄR, k1->art, "Aeusserster Ausdruck muss binaer sein");
    TEST_ANNAHME_GL_G32(AST_AUSDRUCK_BINÄR_LODER, k1->ausdruck->binär.op, "Aeusserster Op muss ∨ sein");
    SYN_knoten_t* rechts = k1->ausdruck->binär.rechts;
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BINÄR, rechts->art, "Rechte Seite muss ∧ sein");
    TEST_ANNAHME_GL_G32(AST_AUSDRUCK_BINÄR_LUND, rechts->ausdruck->binär.op, "Op rechts muss ∧ sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_UNÄR, rechts->ausdruck->binär.rechts->art, "Rechter Operand von ∧ muss ¬c sein");
    TEST_ANNAHME_GL_G32(AST_AUSDRUCK_UNÄR_NEGIERUNG, rechts->ausdruck->binär.rechts->ausdruck->unär.op, "Unaer-Op muss Negierung sein");

    // (a) muss ein Klammerausdruck sein, KEINE Routine!
    SYN_knoten_t* k2 = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("(a)"));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_KLAMMER, k2->art, "(a) darf nicht als Routine geparst werden");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_BEZEICHNER, k2->ausdruck->klammer.ausdruck->art, "Inhalt von (a) muss Bezeichner sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_mehrfach_deklaration_und_für_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // Mehrfach-Deklaration als Anweisung
    SYN_knoten_t* d = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("a, b |= 10."));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_DEKLARATION, d->art, "Mehrfach-Deklaration muss Deklarationsanweisung sein");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(d->anweisung->deklaration.deklaration->deklaration->namen), "Muss 2 Namen enthalten");

    // für ohne Index mit Bereich 0..10
    SYN_knoten_t* f = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("für 0..10 { x }"));
    TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_FÜR, f->art, "Muss Für-Anweisung sein");
    TEST_ANNAHME_IST_NULL(f->anweisung->für.index, "Index muss NULL sein");
    TEST_ANNAHME_GL_G32(AST_KNOTEN_AUSDRUCK_REIHE, f->anweisung->für.bedingung->art, "Bedingung von 'für 0..10' muss Reihe sein");

    // Felder und Elemente als Ziele einer Mehrfachbindung (sss-kb6g): immer zugewiesen, nie deklariert
    static const struct { char* quelle; g32 ort_art; w32 zweites_neu; w32 fehler; } ziele[] = {
        { "p/x; y |= F().", AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, true, false },
        { "f[a; b][i]; y ||= F().", AST_KNOTEN_AUSDRUCK_INDEX, true, false },
        { "*z =; y | G32 = F().", AST_KNOTEN_AUSDRUCK_UNÄR, true, false },
        { "(p); y = F().", AST_KNOTEN_AUSDRUCK_KLAMMER, false, false },
        { "p/x; f[0] |= F().", AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, false, true },
        { "p/x; * ||= F().", AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, false, true },
        { "p/x |; y = F().", AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, false, true },
        { "p/x | [2]G32; y |= F().", AST_KNOTEN_AUSDRUCK_EIGENSCHAFT, true, true },
        { "*; y |= F().", -1, true, false },
    };
    for (g32 i = 0; i < (g32)(sizeof(ziele) / sizeof(ziele[0])); ++i)
    {
        SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("ziele.sss"), bis_text(ziele[i].quelle));
        SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("ziele.sss"), spf_lexer_starten(schöpfer, lexer, 0));
        SYN_knoten_t* m = spf_syn_anweisung_einlesen(schöpfer->pspeicher, syntax);
        TEST_ANNAHME_GL_G32(AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG, m->art, ziele[i].quelle);
        TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(m->anweisung->mehrfach_bindung.ziele), ziele[i].quelle);
        SYN_bindung_ziel_t* erstes = bis_feld_zgr_element(m->anweisung->mehrfach_bindung.ziele, 0);
        SYN_bindung_ziel_t* zweites = bis_feld_zgr_element(m->anweisung->mehrfach_bindung.ziele, 1);
        TEST_ANNAHME_GL_G32(ziele[i].ort_art, erstes->ort != NULL ? (g32)erstes->ort->art : -1, ziele[i].quelle);
        TEST_ANNAHME(!erstes->ist_deklaration, ziele[i].quelle);
        TEST_ANNAHME(zweites->ist_deklaration == ziele[i].zweites_neu, ziele[i].quelle);
        TEST_ANNAHME_GL_G32(ziele[i].fehler, bis_feld_anzahl(syntax->diagnostik.meldungen), ziele[i].quelle);
        TEST_ANNAHME(!ziele[i].fehler || spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG), ziele[i].quelle);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_fehler_erholung_und_ereignisse_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // Error-Recovery: kaputte Tokens vor gueltiger Deklaration
    BIS_text_t eingabe = bis_text(") } . x | G32 = 5.");
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("err.sss"), eingabe);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

    g32 zähler = 0;
    SPF_ereignis_empfänger_t emp = {
        .name = bis_text("syntax_test"),
        .EreignisVerarbeiten = qs_ereignis_test_cb,
        .kontext = &zähler,
    };
    n32 abo_id = spf_ereignis_empfänger_abo(schöpfer->pspeicher, schöpfer, &emp);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("err.sss"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);

    TEST_ANNAHME_IST_NICHT_NULL(asb, "ASB darf bei Fehler-Recovery nicht NULL sein");
    TEST_ANNAHME(spf_diagnostik_hat_meldungen(syntax->diagnostik), "Ungueltige Tokens muessen Diagnose erzeugen");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(asb->anweisungen), "Deklaration nach Synchronisationspunkt muss geparst werden");
    TEST_ANNAHME_GL_G32(2, zähler, "Syntax-Events (Begonnen + Beendet) muessen zugestellt worden sein");

    TEST_ANNAHME_GL_G32(1, spf_ereignis_empfänger_abmelden(schöpfer, abo_id), "Abmelden muss erfolgreich sein");
    zähler = 0;
    SPF_syntax_t* syntax2 = spf_syntax(schöpfer, bis_text("err.sss"), glieder);
    spf_syn_starten(syntax2, 0);
    TEST_ANNAHME_GL_G32(0, zähler, "Nach Abmelden duerfen keine Events mehr ankommen");

    return prüfung_ergebnis_erfolg();
}

// Anzahl der Meldungen »Ausdruck erwartet« beim Einlesen von `quelle`
static g32
syntax_prüfer_fehlende_ausdrücke(SPF_schöpfer_t* schöpfer, const char* quelle)
{
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("leer.sss"), bis_text((char*)quelle));
    SPF_syntax_t* syntax =
        spf_syntax(schöpfer, bis_text("leer.sss"), spf_lexer_starten(schöpfer, lexer, 0));
    spf_syn_starten(syntax, 0);

    g32 erg = 0;
    for (g32 i = 0; i < bis_feld_anzahl(syntax->diagnostik.meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(syntax->diagnostik.meldungen, i);
        erg += m->fehler->kennung == SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK;
    }
    return erg;
}

Prüfung_Ergebnis
syntax_prüfer_fehlender_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // Früher galt jeder dieser Anfangswerte stillschweigend als nicht angegeben
    static const char* const fehlt[] = {
        "x | G32 = .",
        "A || () { x | G32 = . }",
        "A || (a | G32 = ) { }",
        "S || schablone { x | G32 = . }",
        "V || variante { A = . }",
        // Der leere Eintrag verschwand und schob die folgenden nach vorn
        "x | [2]G32 = { ; 7 }.",
        "A || () { x = 1 + . }",
        // Je Zeile nur eine Meldung
        "A || () { x | G32 = ,. }",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehlt) / sizeof(fehlt[0])); ++i)
    {
        if (syntax_prüfer_fehlende_ausdrücke(schöpfer, fehlt[i]) != 1)
        {
            printf("\n  %s\n", fehlt[i]);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Genau eine Meldung erwartet"));
        }
    }

    // Hier fehlt nichts
    static const char* const gültig[] = {
        "x | []G32.",
        "A || (a | []N8) -> [][]G32 { }",
        "x | [2]G32 = { 1; 2; }.",
        "A || () { ergo. }",
        "A || (x | G32) -> G32 { ergo x. }",
    };
    for (g32 i = 0; i < (g32)(sizeof(gültig) / sizeof(gültig[0])); ++i)
    {
        if (syntax_prüfer_fehlende_ausdrücke(schöpfer, gültig[i]) != 0)
        {
            printf("\n  %s\n", gültig[i]);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Keine Meldung erwartet"));
        }
    }

    return prüfung_ergebnis_erfolg();
}

static g32
syntax_prüfer_meldungen(SPF_schöpfer_t* schöpfer, const char* quelle)
{
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("vertrag.sss"), bis_text((char*)quelle));
    SPF_syntax_t* syntax =
        spf_syntax(schöpfer, bis_text("vertrag.sss"), spf_lexer_starten(schöpfer, lexer, 0));
    spf_syn_starten(syntax, 0);
    return bis_feld_anzahl(syntax->diagnostik.meldungen);
}

Prüfung_Ergebnis
syntax_prüfer_vertrag_fehler_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // Früher wurde alles Unpassende stillschweigend übergangen
    static const char* const fehler[] = {
        "C || vertrag : Ober { }",
        "C || vertrag : Ober ∧ Zweiter { M || (*ego). }",
        "C || vertrag Ober { }",
        "C || vertrag { 5 + }",
        "C || vertrag { E : typ. M || (*ego). }",
        "C || vertrag { E | typ : Ober. M || (*ego). }",
        "C || vertrag { ",
        "impl S : Ober { }",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehler) / sizeof(fehler[0])); ++i)
    {
        if (syntax_prüfer_meldungen(schöpfer, fehler[i]) != 1)
        {
            printf("\n  %s\n", fehler[i]);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Genau eine Meldung erwartet"));
        }
    }

    if (syntax_prüfer_meldungen(schöpfer,
            "C || vertrag | A ∧ B { E | typ | A. n | G32. M || (*ego). N || (*ego) -> G32 { ergo 0. } }") != 0)
    {
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Keine Meldung erwartet"));
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_fehlende_glieder_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    (void)prüfer;
    // Fehlende Glieder und unpassende Zeilen gingen früher stillschweigend durch
    static const char* const fehler[] = {
        "S || schablone { x | G32 y | G32 }",
        "A || () { x | G32 = 1 y | G32 = 2 }",
        "A || () { x = 1. x = 2 x = 3. }",
        "A || () { raus }",
        "A || () { x | G32 = 1.",
        "A || () { f(1; 2 }",
        "V || variante { A B. }",
        "S || schablone { 5. x | G32. }",
        "V || variante { 5. A. }",
        "V || variante { A | { 5. x | G32. } }",
        "impl S { 5 + }",
        "impl S { W || variante { A. } M || (*ego) { } }",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehler) / sizeof(fehler[0])); ++i)
    {
        if (syntax_prüfer_meldungen(schöpfer, fehler[i]) != 1)
        {
            printf("\n  %s\n", fehler[i]);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Genau eine Meldung erwartet"));
        }
    }

    // `name[…]` ist ohne folgendes '|' ein Index, keine Parameterliste
    static const char* const gültig[] = {
        "A || () { stufen | [2]G32. stufen[1] = 3. f(stufen[1] == 3). }",
        "Liste[T] || schablone { x | T. }",
        "V || variante { A. B | G32. C | { x | G32. } }",
        // Ein leerer Block hinter einer Bedingung ist kein Muster, auch wenn die nächste Anweisung ein `=` hat
        "A || () { wenn (x == 5) { } x = 6. }",
        "A || () { wenn x == 5 { } x = 6. }",
        "A || () { wenn (a) { } sonst { } x = 6. }",
        "A || () { solange (F()) { } x = 6. }",
        "A || () { wenn (a) { y = 1. } wenn (b) { } y |= 2. }",
        "A || () { wenn { } = p { x = 1. } }",
        "A || () { wenn { /x = 0 } = p { } x = 6. }",
    };
    for (g32 i = 0; i < (g32)(sizeof(gültig) / sizeof(gültig[0])); ++i)
    {
        if (syntax_prüfer_meldungen(schöpfer, gültig[i]) != 0)
        {
            printf("\n  %s\n", gültig[i]);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Keine Meldung erwartet"));
        }
    }

    return prüfung_ergebnis_erfolg();
}

void
syntax_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer, FILE* ausgabe)
{
    qs_zwischenüberschrift(ausgabe, "Ausdruck Prüfungen");

    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ganzzahlausdruck"), syntax_prüfer_ganzzahl_literal_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Dezimalzahlausdruck"), syntax_prüfer_dezimal_literal_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bezeichnerausdruck"), syntax_prüfer_bezeichner_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Textausdruck"), syntax_prüfer_text_literal_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Binärausdruck"), syntax_prüfer_binär_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Unärausdruck"), syntax_prüfer_unär_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Klammerausdruck"), syntax_prüfer_klammer_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Indexausdruck"), syntax_prüfer_index_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Eigenschaftsausdruck"), syntax_prüfer_eigenschaft_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Aufrufausdruck"), syntax_prüfer_aufruf_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Reihenausdruck"), syntax_prüfer_reihe_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Importausdruck"), syntax_prüfer_import_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ausführungsausdruck"), syntax_prüfer_ausführen_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Kompositumsausdruck"), syntax_prüfer_kompositum_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routineausdruck"), syntax_prüfer_routine_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Schablonenausdruck"), syntax_prüfer_schablone_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Optionsausdruck"), syntax_prüfer_option_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Pratt Präzedenz und Postfix"), syntax_prüfer_pratt_präzedenz_und_postfix_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Logik Operatoren und Klammer eindeutig"), syntax_prüfer_logik_und_klammer_eindeutig_prüfen, ausgabe);

    qs_zwischenüberschrift(ausgabe, "Anweisung Prüfungen");

    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zuweisungsanweisung"), syntax_prüfer_zuweisung_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Wenn-Anweisung"), syntax_prüfer_wenn_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Für-Anweisung"), syntax_prüfer_für_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Solange-Anweisung"), syntax_prüfer_solange_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Block-Anweisung"), syntax_prüfer_block_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Variable Deklarationsanweisung"), syntax_prüfer_deklaration_variable_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routinesignatur Deklarationsanweisung"), syntax_prüfer_deklaration_funktion_signatur_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine Deklarationsanweisung"), syntax_prüfer_deklaration_routine_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Res-Anweisung"), syntax_prüfer_res_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ausgabe-Anweisung"), syntax_prüfer_ausgabe_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiter-Anweisung"), syntax_prüfer_weiter_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Raus-Anweisung"), syntax_prüfer_raus_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Sprung-Anweisung"), syntax_prüfer_sprung_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Markierung-Anweisung"), syntax_prüfer_markierung_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Mehrfach-Deklaration, Ziele einer Mehrfachbindung und Für ohne Index"), syntax_prüfer_mehrfach_deklaration_und_für_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fehler-Recovery und Event-Dispatch"), syntax_prüfer_fehler_erholung_und_ereignisse_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fehlender Ausdruck wird gemeldet"), syntax_prüfer_fehlender_ausdruck_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fehler in Vertrag und impl-Kopf werden gemeldet"), syntax_prüfer_vertrag_fehler_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fehlende Glieder und unpassende Zeilen werden gemeldet"), syntax_prüfer_fehlende_glieder_prüfen, ausgabe);

    qs_zwischenüberschrift(ausgabe, "Spezifizierung Prüfungen");

    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bezeichner-Spezifizierung"), syntax_prüfer_bezeichner_spezifizierung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zeiger-Spezifizierung"), syntax_prüfer_zeiger_spezifizierung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Feld-Spezifizierung"), syntax_prüfer_feld_spezifizierung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine-Spezifizierung"), syntax_prüfer_routine_spezifizierung_prüfen, ausgabe);
}
