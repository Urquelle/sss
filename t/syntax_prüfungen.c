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

SPF_syn_ausdruck_t*
syntax_prüfer_ausdruck_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = syntax_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer->fspeicher, glieder);
    SPF_syn_ausdruck_t* erg = spf_syn_ausdruck_einlesen(schöpfer->fspeicher, syntax);
    TEST_ANNAHME_NULL(erg->basis->art != SPF_SYN_KNOTEN_AUSDRUCK_UNGÜLTIG, FEHLER_PARSEN_AUSDRUCK);

    return erg;
}

SPF_syn_anweisung_t*
syntax_prüfer_anweisung_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = syntax_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer->fspeicher, glieder);
    SPF_syn_anweisung_t* erg = spf_syn_anweisung_einlesen(schöpfer->fspeicher, syntax);
    TEST_ANNAHME_NULL(erg->basis->art != SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG, FEHLER_PARSEN_ANWEISUNG);
    TEST_ANNAHME_GL_G32_NULL(SPF_GLIED_ENDE, spf_syn_glied(syntax, 0)->art, "Falsches Glied");

    return erg;
}

SPF_syn_spezifizierung_t*
syntax_prüfer_spezifizierung_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = syntax_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer->fspeicher, glieder);
    SPF_syn_spezifizierung_t* erg = spf_syn_spezifizierung_einlesen(schöpfer->fspeicher, syntax);
    TEST_ANNAHME_NULL(erg->basis->art != SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, FEHLER_PARSEN_SPEZIFIZIERUNG);

    return erg;
}

void
syntax_prüfer_ausdruck_aufräumen(SPF_syn_ausdruck_t* ausdruck)
{
    //
}

void
syntax_prüfer_anweisung_aufräumen(SPF_syn_anweisung_t* anweisung)
{
    //
}

void
syntax_prüfer_spezifizierung_aufräumen(SPF_syn_spezifizierung_t* spezifizierung)
{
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
    prüfer->prüfungen_ausgeführt += 1;
    fprintf(ausgabe, "Prüfung läuft: %s ... ", name.daten);
    if (prüfung(schöpfer, prüfer).erfolg == SSS_ERFOLG)
    {
        prüfer->prüfungen_bestanden += 1;
        fprintf(ausgabe, "ERFOLG\n");
    }
    else
    {
        fprintf(ausgabe, "FEHLSCHLAG\n");
    }
}

Prüfung_Ergebnis
syntax_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("42"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(42, ausdruck->ganzzahl.wert, "Falscher Ganzzahlwert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_dezimal_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("3,14"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_DEZIMALZAHL, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    float diff = fabs(3.14f - ausdruck->dezimalzahl.wert);
    TEST_ANNAHME(diff < 0.001, "Falscher Dezimalwert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_bezeichner_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("variable"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("variable", ausdruck->bezeichner.wert.daten, "Falscher Bezeichnerwert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("»Hallo«"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_TEXT, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("Hallo", ausdruck->text.wert.daten, "Falscher Textwert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_binär_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("1 + 2"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BINÄR, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_AUSDRUCK_BINÄR_ADDITION, ausdruck->binär.op, "Falscher Operator");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->binär.links->basis->art, "Falscher linker Operantentyp");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->binär.rechts->basis->art, "Falscher rechter Operantentyp");
    TEST_ANNAHME_GL_G32(1, ausdruck->binär.links->ganzzahl.wert, "Falscher linker Wert");
    TEST_ANNAHME_GL_G32(2, ausdruck->binär.rechts->ganzzahl.wert, "Falscher rechter Wert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_unär_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("-5"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_UNÄR, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_AUSDRUCK_UNÄR_MINUS, ausdruck->unär.op, "Falscher Operator");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->unär.ausdruck->basis->art, "Falscher Operantentyp");
    TEST_ANNAHME_GL_G32(5, ausdruck->unär.ausdruck->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_klammer_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("(3 + 4)"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_KLAMMER, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BINÄR, ausdruck->klammer.ausdruck->basis->art, "Falscher innerer Ausdruckstyp");
    SPF_syn_ausdruck_t* bin = ausdruck->klammer.ausdruck;
    TEST_ANNAHME_GL_G32(SPF_SYN_AUSDRUCK_BINÄR_ADDITION, bin->binär.op, "Falscher Operator");
    TEST_ANNAHME_GL_G32(3, bin->binär.links->ganzzahl.wert, "Falscher linker Wert");
    TEST_ANNAHME_GL_G32(4, bin->binär.rechts->ganzzahl.wert, "Falscher rechter Wert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("feld[5]"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_INDEX, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, ausdruck->index.basis->basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("feld", ausdruck->index.basis->bezeichner.wert.daten, "Falscher Basisname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->index.index->basis->art, "Falscher Indextyp");
    TEST_ANNAHME_GL_G32(5, ausdruck->index.index->ganzzahl.wert, "Falscher Indexwert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("objekt/eigenschaft"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_EIGENSCHAFT, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, ausdruck->eigenschaft.basis->basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("objekt", ausdruck->eigenschaft.basis->bezeichner.wert.daten, "Falscher Basisname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, ausdruck->eigenschaft.eigenschaft->basis->art, "Falscher Eigenschaftstyp");
    TEST_ANNAHME_TXTGL("eigenschaft", ausdruck->eigenschaft.eigenschaft->bezeichner.wert.daten, "Falscher Eigenschaftsname");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("routine(1; 2)"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_AUFRUF, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, ausdruck->aufruf.basis->basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("routine", ausdruck->aufruf.basis->bezeichner.wert.daten, "Falscher Funktionsname");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(ausdruck->aufruf.argumente), "Falsche Anzahl an Argumenten");
    SPF_syn_ausdruck_t* arg0 = bis_feld_zgr_element(ausdruck->aufruf.argumente, 0);
    SPF_syn_ausdruck_t* arg1 = bis_feld_zgr_element(ausdruck->aufruf.argumente, 1);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, arg0->basis->art, "Falscher Argumenttyp 1");
    TEST_ANNAHME_GL_G32(1, arg0->ganzzahl.wert, "Falscher Argumentwert 1");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, arg1->basis->art, "Falscher Argumenttyp 2");
    TEST_ANNAHME_GL_G32(2, arg1->ganzzahl.wert, "Falscher Argumentwert 2");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_reihe_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("1..5"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_REIHE, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->reihe.min->basis->art, "Falscher Min-Typ");
    TEST_ANNAHME_GL_G32(1, ausdruck->reihe.min->ganzzahl.wert, "Falscher Min-Wert");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, ausdruck->reihe.max->basis->art, "Falscher Max-Typ");
    TEST_ANNAHME_GL_G32(5, ausdruck->reihe.max->ganzzahl.wert, "Falscher Max-Wert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_import_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("#import »modul«"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_IMPORT, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("modul", ausdruck->import.dateiname.daten, "Falscher Dateiname");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_ausführen_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("#! »kommando«"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_AUSFÜHREN, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_TEXT, ausdruck->ausführen.ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_TXTGL("kommando", ausdruck->ausführen.ausdruck->text.wert.daten, "Falscher Kommando-Text");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("{1; /feld = 2}"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_KOMPOSITUM, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    BIS_Feld(SPF_syn_ausdruck_kompositum_eigenschaft_t) eigenschaften = ausdruck->kompositum.eigenschaften;
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(eigenschaften), "Falsche Anzahl an Eigenschaften");

    SPF_syn_ausdruck_kompositum_eigenschaft_t* e0 = bis_feld_zgr_element(eigenschaften, 0);
    TEST_ANNAHME_IST_NICHT_NULL(e0, "Eigenschaft darf nicht NULL sein");
    TEST_ANNAHME(!e0->ist_benamt, "Erste Eigenschaft sollte unbenannt sein");
    TEST_ANNAHME_GL_G32(1, e0->ausdruck->ganzzahl.wert, "Falscher Wert erste Eigenschaft");

    SPF_syn_ausdruck_kompositum_eigenschaft_t* e1 = bis_feld_zgr_element(eigenschaften, 1);
    TEST_ANNAHME_IST_NICHT_NULL(e1, "Eigenschaft darf nicht NULL sein");
    TEST_ANNAHME(e1->ist_benamt, "Zweite Eigenschaft sollte benannt sein");
    TEST_ANNAHME_TXTGL("feld", e1->name.daten, "Falscher Name zweite Eigenschaft");
    TEST_ANNAHME_GL_G32(2, e1->ausdruck->ganzzahl.wert, "Falscher Wert zweite Eigenschaft");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_routine_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("(x | g32) -> g32 { res 42 }"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_ROUTINE, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    BIS_Feld(SPF_syn_deklaration_t) params = ausdruck->routine.parameter;
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(params), "Falsche Anzahl an Parametern");

    SPF_syn_deklaration_t* p0 = bis_feld_zgr_element(params, 0);
    BIS_text_t n0 = *(BIS_text_t*)bis_feld_zgr_element(p0->namen, 0);

    TEST_ANNAHME_TXTGL("x", n0.daten, "Falscher Parametername");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, ausdruck->routine.rückgabe->basis->art, "Falscher Rückgabetyp");
    TEST_ANNAHME_TXTGL("g32", ausdruck->routine.rückgabe->bezeichner.name.daten, "Falscher Rückgabe-Name");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, ausdruck->routine.rumpf->basis->art, "Falscher Rumpf-Typ");

    SPF_syn_anweisung_t* rumpf = ausdruck->routine.rumpf;
    SPF_syn_anweisung_t* a0 = bis_feld_zgr_element(rumpf->block.anweisungen, 0);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_RES, a0->basis->art, "Falscher Rumpf-Typ");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_schablone_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("schablone { x | g32. }"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_SCHABLONE, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);

    BIS_Feld(SPF_syn_deklaration_t) eigenschaften = ausdruck->schablone.eigenschaften;
    SPF_syn_deklaration_t* e0 = bis_feld_zgr_element(eigenschaften, 0);
    BIS_text_t n0 = *(BIS_text_t*)bis_feld_zgr_element(e0->namen, 0);

    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(eigenschaften), "Falsche Anzahl an Eigenschaften");
    TEST_ANNAHME_TXTGL("x", n0.daten, "Falscher Eigenschaftsname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, e0->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("g32", e0->spezifizierung->bezeichner.name.daten, "Falscher Typname");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_option_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_ausdruck_t* ausdruck = syntax_prüfer_ausdruck_einlesen(schöpfer, bis_text("option { A | g32 = 1. }"));
    TEST_ANNAHME_IST_NICHT_NULL(ausdruck, "Ausdruck darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_OPTION, ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);

    BIS_Feld(SPF_syn_deklaration_t) eigenschaften = ausdruck->option.eigenschaften;
    SPF_syn_deklaration_t* e0 = bis_feld_zgr_element(eigenschaften, 0);
    BIS_text_t n0 = *(BIS_text_t*)bis_feld_zgr_element(e0->namen, 0);

    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(eigenschaften), "Falsche Anzahl an Eigenschaften");
    TEST_ANNAHME_TXTGL("A", n0.daten, "Falscher Variantenname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, e0->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("g32", e0->spezifizierung->bezeichner.name.daten, "Falscher Typname");
    TEST_ANNAHME_GL_G32(1, e0->initialisierung->ganzzahl.wert, "Falscher Initialisierungswert");
    syntax_prüfer_ausdruck_aufräumen(ausdruck);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_zuweisung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("x = 42"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG, anweisung->zuweisung.op->art, "Falscher Zuweisungsoperator");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->zuweisung.links->basis->art, "Falscher linker Ausdruckstyp");
    TEST_ANNAHME_TXTGL("x", anweisung->zuweisung.links->bezeichner.wert.daten, "Falscher Bezeichner");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, anweisung->zuweisung.rechts->basis->art, "Falscher rechter Ausdruckstyp");
    TEST_ANNAHME_GL_G32(42, anweisung->zuweisung.rechts->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("wenn x { 42 } sonst { 0 }"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_WENN, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->wenn.bedingung->basis->art, "Falscher Bedingungstyp");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, anweisung->wenn.rumpf->basis->art, "Falscher Rumpftyp");
    TEST_ANNAHME(anweisung->wenn.alternative != NULL, "Sonst-Zweig sollte vorhanden sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, anweisung->wenn.alternative->wenn.rumpf->basis->art, "Falscher Sonst-Rumpftyp");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("für i : 1..5 { x }"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_FÜR, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->für.index->basis->art, "Falscher Indextyp");
    TEST_ANNAHME_TXTGL("i", anweisung->für.index->bezeichner.wert.daten, "Falscher Indexname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_REIHE, anweisung->für.bedingung->basis->art, "Falscher Bedingungstyp");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, anweisung->für.rumpf->basis->art, "Falscher Rumpftyp");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("solange x < y { x = x + 1. }"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_SOLANGE, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BINÄR, anweisung->solange.bedingung->basis->art, "Falscher Indextyp");
    TEST_ANNAHME_TXTGL("x", anweisung->solange.bedingung->binär.links->bezeichner.wert.daten, "Falscher Indexname");
    TEST_ANNAHME_TXTGL("y", anweisung->solange.bedingung->binär.rechts->bezeichner.wert.daten, "Falscher Indexname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, anweisung->solange.rumpf->basis->art, "Falscher Rumpftyp");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("weiter."));

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_WEITER, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("raus."));

    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_RAUS, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_sprung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("sprung zur_marke."));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_SPRUNG, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_BEZEICHNER, anweisung->sprung.markierung->basis->art, "Falscher Indextyp");
    TEST_ANNAHME_TXTGL("zur_marke", anweisung->sprung.markierung->bezeichner.wert.daten, "Falscher Indexname");

    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_markierung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("<markierung1>."));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_MARKIERUNG, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_TXTGL("markierung1", anweisung->markierung.markierung.daten, "Falscher Indexname");

    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("{ x = 1. y = 2 }"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_BLOCK, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    BIS_Feld(SPF_syn_anweisung_t) anweisungen = anweisung->block.anweisungen;
    SPF_syn_anweisung_t* a0 = bis_feld_zgr_element(anweisungen, 0);
    SPF_syn_anweisung_t* a1 = bis_feld_zgr_element(anweisungen, 1);

    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(anweisungen), "Falsche Anzahl an Anweisungen");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG, a0->basis->art, "Falscher Typ der ersten Anweisung");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_ZUWEISUNG, a1->basis->art, "Falscher Typ der zweiten Anweisung");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_deklaration_variable_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("x | g32 = 42"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    SPF_syn_deklaration_t* deklaration = anweisung->deklaration.deklaration;
    BIS_text_t n0 = *(BIS_text_t*)bis_feld_zgr_element(deklaration->namen, 0);

    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_DEKLARATION_VARIABLE, deklaration->basis->art, "Falscher Deklarationstyp");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(deklaration->namen), "Falsche Anzahl an Namen");
    TEST_ANNAHME_TXTGL("x", n0.daten, "Falscher Variablenname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, deklaration->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(42, deklaration->initialisierung->ganzzahl.wert, "Falscher Initialisierungswert");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_deklaration_routine_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("xyz || (a| g32 = -314; b| d64; c| n32 = 15) -> g32 { res 10. }"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);

    SPF_syn_deklaration_t* deklaration = anweisung->deklaration.deklaration;
    SPF_syn_ausdruck_t* ausdruck = deklaration->routine.ausdruck;

    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_DEKLARATION_ROUTINE, deklaration->basis->art, "Falscher Deklarationstyp");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(deklaration->namen), "Falsche Anzahl an Namen");

    SPF_syn_deklaration_t* p0 = bis_feld_zgr_element(ausdruck->routine.parameter, 0);
    BIS_text_t n0 = *(BIS_text_t*)bis_feld_zgr_element(deklaration->namen, 0);
    BIS_text_t p0n0 = *(BIS_text_t*)bis_feld_zgr_element(p0->namen, 0);
    TEST_ANNAHME_TXTGL("xyz", n0.daten, "Falscher Variablenname");
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(ausdruck->routine.parameter), "Falsche Anzahl an Parametern");
    TEST_ANNAHME_TXTGL("a", p0n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p0->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("g32", p0->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");

    SPF_syn_deklaration_t* p1 = bis_feld_zgr_element(ausdruck->routine.parameter, 1);
    BIS_text_t p1n0 = *(BIS_text_t*)bis_feld_zgr_element(p1->namen, 0);
    TEST_ANNAHME_TXTGL("b", p1n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p1->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("d64", p1->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");

    SPF_syn_deklaration_t* p2 = bis_feld_zgr_element(ausdruck->routine.parameter, 2);
    BIS_text_t p2n0 = *(BIS_text_t*)bis_feld_zgr_element(p2->namen, 0);
    TEST_ANNAHME_TXTGL("c", p2n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p2->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("n32", p2->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");

    TEST_ANNAHME_UNGL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, ausdruck->routine.rückgabe->basis->art, "Falscher Datentyp der Funktionsrückgabe");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, ausdruck->routine.rückgabe->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_UNGL_G32(SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG, ausdruck->routine.rumpf->basis->art, "Falscher Datentyp des Funktionsrumpfs");

    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_deklaration_funktion_signatur_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("xyz || (a| g32 = -314; b| d64; c| n32 = 15) -> g32."));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    SPF_syn_deklaration_t* deklaration = anweisung->deklaration.deklaration;
    SPF_syn_ausdruck_t* ausdruck = deklaration->routine.ausdruck;
    BIS_text_t n0 = *(BIS_text_t*)bis_feld_zgr_element(deklaration->namen, 0);
    SPF_syn_deklaration_t* p0 = bis_feld_zgr_element(ausdruck->routine.parameter, 0);
    SPF_syn_deklaration_t* p1 = bis_feld_zgr_element(ausdruck->routine.parameter, 1);
    SPF_syn_deklaration_t* p2 = bis_feld_zgr_element(ausdruck->routine.parameter, 2);
    BIS_text_t p0n0 = *(BIS_text_t*)bis_feld_zgr_element(p0->namen, 0);
    BIS_text_t p1n0 = *(BIS_text_t*)bis_feld_zgr_element(p1->namen, 0);
    BIS_text_t p2n0 = *(BIS_text_t*)bis_feld_zgr_element(p2->namen, 0);

    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_DEKLARATION, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_DEKLARATION_ROUTINE, deklaration->basis->art, "Falscher Deklarationstyp");
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(deklaration->namen), "Falsche Anzahl an Namen");
    TEST_ANNAHME_TXTGL("xyz", n0.daten, "Falscher Variablenname");
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(ausdruck->routine.parameter), "Falsche Anzahl an Parametern");
    TEST_ANNAHME_TXTGL("a", p0n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p0->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("g32", p0->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");
    TEST_ANNAHME_TXTGL("b", p1n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p1->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("d64", p1->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");
    TEST_ANNAHME_TXTGL("c", p2n0.daten, "Falscher Name des Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p2->spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("n32", p2->spezifizierung->bezeichner.name.daten, "Falscher Name der Spezifizierung");
    TEST_ANNAHME_UNGL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_UNGÜLTIG, ausdruck->routine.rückgabe->basis->art, "Falscher Datentyp der Funktionsrückgabe");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, ausdruck->routine.rückgabe->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_UNGÜLTIG, ausdruck->routine.rumpf->basis->art, "Falscher Datentyp des Funktionsrumpfs");

    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_anweisung_t* anweisung = syntax_prüfer_anweisung_einlesen(schöpfer, bis_text("res 42"));
    TEST_ANNAHME_IST_NICHT_NULL(anweisung, "Anweisung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_ANWEISUNG_RES, anweisung->basis->art, FEHLER_FALSCHER_ANWEISUNGSTYP);
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, anweisung->res.ausdruck->basis->art, FEHLER_FALSCHER_AUSDRUCKSTYP);
    TEST_ANNAHME_GL_G32(42, anweisung->res.ausdruck->ganzzahl.wert, "Falscher Wert");
    syntax_prüfer_anweisung_aufräumen(anweisung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_bezeichner_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_spezifizierung_t* spezifizierung = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("g32"));
    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_TXTGL("g32", spezifizierung->bezeichner.name.daten, "Falscher Bezeichnername");
    syntax_prüfer_spezifizierung_aufräumen(spezifizierung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_spezifizierung_t* spezifizierung = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("*g32"));
    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ZEIGER, spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->zeiger.basis->basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("g32", spezifizierung->zeiger.basis->bezeichner.name.daten, "Falscher Basisname");
    syntax_prüfer_spezifizierung_aufräumen(spezifizierung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_spezifizierung_t* spezifizierung = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("[5]g32"));
    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_FELD, spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->feld.basis->basis->art, "Falscher Basistyp");
    TEST_ANNAHME_TXTGL("g32", spezifizierung->feld.basis->bezeichner.name.daten, "Falscher Basisname");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_AUSDRUCK_GANZZAHL, spezifizierung->feld.index->basis->art, "Falscher Indextyp");
    TEST_ANNAHME_GL_G32(5, spezifizierung->feld.index->ganzzahl.wert, "Falscher Indexwert");
    syntax_prüfer_spezifizierung_aufräumen(spezifizierung);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
syntax_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer)
{
    SPF_syn_spezifizierung_t* spezifizierung = syntax_prüfer_spezifizierung_einlesen(schöpfer, bis_text("(g32; *u8) -> bool"));
    TEST_ANNAHME_IST_NICHT_NULL(spezifizierung, "Spezifizierung darf nicht NULL sein");
    BIS_Feld(SPF_syn_spezifizierung_t) params = spezifizierung->routine.parameter;
    SPF_syn_spezifizierung_t* p0 = bis_feld_zgr_element(params, 0);
    SPF_syn_spezifizierung_t* p1 = bis_feld_zgr_element(params, 1);

    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ROUTINE, spezifizierung->basis->art, "Falscher Spezifizierungstyp");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(params), "Falsche Anzahl an Parametern");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, p0->basis->art, "Falscher Typ des ersten Parameters");
    TEST_ANNAHME_TXTGL("g32", p0->bezeichner.name.daten, "Falscher Name des ersten Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_ZEIGER, p1->basis->art, "Falscher Typ des zweiten Parameters");
    TEST_ANNAHME_GL_G32(SPF_SYN_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER, spezifizierung->routine.rückgabe->basis->art, "Falscher Rückgabetyp");
    TEST_ANNAHME_TXTGL("bool", spezifizierung->routine.rückgabe->bezeichner.name.daten, "Falscher Rückgabename");
    syntax_prüfer_spezifizierung_aufräumen(spezifizierung);

    return prüfung_ergebnis_erfolg();
}

void
syntax_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer, FILE* ausgabe)
{
    fprintf(ausgabe, "\n--- Ausdruck Prüfungen ---\n");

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

    fprintf(ausgabe, "\n--- Anweisung Prüfungen ---\n");

    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zuweisungsanweisung"), syntax_prüfer_zuweisung_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Wenn-Anweisung"), syntax_prüfer_wenn_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Für-Anweisung"), syntax_prüfer_für_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Solange-Anweisung"), syntax_prüfer_solange_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Block-Anweisung"), syntax_prüfer_block_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Variable Deklarationsanweisung"), syntax_prüfer_deklaration_variable_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routinesignatur Deklarationsanweisung"), syntax_prüfer_deklaration_funktion_signatur_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine Deklarationsanweisung"), syntax_prüfer_deklaration_routine_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Res-Anweisung"), syntax_prüfer_res_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiter-Anweisung"), syntax_prüfer_weiter_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Raus-Anweisung"), syntax_prüfer_raus_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Sprung-Anweisung"), syntax_prüfer_sprung_anweisung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Markierung-Anweisung"), syntax_prüfer_markierung_anweisung_prüfen, ausgabe);

    fprintf(ausgabe, "\n--- Spezifizierung Prüfungen ---\n");

    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bezeichner-Spezifizierung"), syntax_prüfer_bezeichner_spezifizierung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zeiger-Spezifizierung"), syntax_prüfer_zeiger_spezifizierung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Feld-Spezifizierung"), syntax_prüfer_feld_spezifizierung_prüfen, ausgabe);
    syntax_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine-Spezifizierung"), syntax_prüfer_routine_spezifizierung_prüfen, ausgabe);

    fprintf(ausgabe, "\n_syntax Prüfungsergebnis: %d/%d Prüfungen bestanden\n", prüfer->prüfungen_bestanden, prüfer->prüfungen_ausgeführt);
}
