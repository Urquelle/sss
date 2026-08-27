#include "lexer_prüfungen.h"

#include "bis/feld.h"
#include "spf/lexer.h"

#include <math.h>

Lexer_Prüfer
lexer_prüfer(void)
{
    Lexer_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

BIS_Feld(SPF_glied_t)
lexer_prüfer_lex(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lt, BIS_text_t eingabe)
{
    SPF_lexer_t* lexer = spf_lexer(schöpfer->fspeicher, bis_text("test.txt"), eingabe);

    BIS_Feld(SPF_glied_t) erg = spf_lexer_starten(schöpfer, lexer, 0);

    return erg;
}

void
lexer_prüfer_aufräumen(Lexer_Prüfer* lt, BIS_Feld(SPF_glied_t)* glieder)
{
    bis_feld_leeren(glieder);
}

void
lexer_prüfer_ausführen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* lp, BIS_text_t name, Lexer_Prüfung* prüfung, FILE* ausgabe)
{
    lp->prüfungen_ausgeführt += 1;
    fprintf(ausgabe, "Prüfung läuft: %.*s ... ", (int)name.größe, name.daten);
    if (prüfung(schöpfer, lp).erfolg == SSS_ERFOLG)
    {
        lp->prüfungen_bestanden += 1;
        fprintf(ausgabe, "ERFOLG\n");
    }
    else
    {
        fprintf(ausgabe, "FEHLSCHLAG\n");
    }
}

Prüfung_Ergebnis
lexer_prüfer_einfache_glieder_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("@ . , : ; | ( ) [ ] { } + - * / # ! % & = < > ∨ ∧"));

    TEST_ANNAHME_GL_G32(26, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_KLAMMERAFFE,    ERG(0)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PUNKT,          ERG(1)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_KOMMA,          ERG(2)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_DOPPELPUNKT,    ERG(3)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_STRICHPUNKT,    ERG(4)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BALKEN,         ERG(5)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_RKLAMMER_AUF,   ERG(6)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_RKLAMMER_ZU,    ERG(7)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_EKLAMMER_AUF,   ERG(8)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_EKLAMMER_ZU,    ERG(9)->art,  "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GKLAMMER_AUF,   ERG(10)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GKLAMMER_ZU,    ERG(11)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PLUS,           ERG(12)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_MINUS,          ERG(13)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_STERN,          ERG(14)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PISA,           ERG(15)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_RAUTE,          ERG(16)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_AUSRUFEZEICHEN, ERG(17)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PROZENT,        ERG(18)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_KAUFMANNSUND,   ERG(19)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG,      ERG(20)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_KLEINER,        ERG(21)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GRÖẞER,         ERG(22)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_LODER,          ERG(23)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_LUND,           ERG(24)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ENDE,           ERG(25)->art, "Falsche Gliedart");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_zusammengesetzte_glieder_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text(".. += -> |> <| <= >= != == =>"));

    TEST_ANNAHME_GL_G32(11, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PUNKT_PUNKT,    ERG(0)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG_PLUS, ERG(1)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PFEIL,          ERG(2)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_DREIECK_RECHTS, ERG(3)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_DREIECK_LINKS,  ERG(4)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_KLEINER_GLEICH, ERG(5)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GRÖẞER_GLEICH,  ERG(6)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_UNGLEICH,       ERG(7)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GLEICH,         ERG(8)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_FOLGERUNG,      ERG(9)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ENDE,           ERG(10)->art, "Falsche Gliedart");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_nummern_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("123 45,67 10b1000"));

    TEST_ANNAHME_GL_G32(4, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GANZZAHL, ERG(0)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(123, ERG(0)->gz.wert, "Falscher Ganzzahlwert");
    TEST_ANNAHME_GL_G32(SPF_GLIED_DEZIMALZAHL, ERG(1)->art, "Falsche Gliedart");
    float dezimal_diff = fabs(45.67f - ERG(1)->dz.wert);
    TEST_ANNAHME(dezimal_diff < 0.001, "Falscher Dezimalwert");
    TEST_ANNAHME_GL_G32(SPF_GLIED_GANZZAHL, ERG(2)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(10, ERG(2)->gz.basis, "Falscher Basiswert");
    TEST_ANNAHME_GL_G32(1000, ERG(2)->gz.wert, "Falscher Wert");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_bezeichner_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("wie_gehts Hallo123 👨‍⚕️🙉😅 ᚠᚢᚦᚨᚱᚲᚷᚹᚻᚾᛁᛃᛇᛈᛉᛋᛏᛒ カタカナ"));

    TEST_ANNAHME_GL_G32(6, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(0)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("wie_gehts", ERG(0)->text.daten, "Falscher Bezeichner");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(1)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("Hallo123", ERG(1)->text.daten, "Falscher Bezeichner");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(2)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("👨‍⚕️🙉😅", ERG(2)->text.daten, "Falscher Bezeichner");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(3)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("ᚠᚢᚦᚨᚱᚲᚷᚹᚻᚾᛁᛃᛇᛈᛉᛋᛏᛒ", ERG(3)->text.daten, "Falscher Bezeichner");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(4)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("カタカナ", ERG(4)->text.daten, "Falscher Bezeichner");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_text_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("»Hallo Welt« »Escaped \\\" Quote«"));

    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_TEXT, ERG(0)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("Hallo Welt", ERG(0)->text.daten, "Wrong text content");
    TEST_ANNAHME_GL_G32(SPF_GLIED_TEXT, ERG(1)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("Escaped \\\" Quote", ERG(1)->text.daten, "Wrong text content");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_test_kommentare(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("## Comment\n code ##( nested ##( comment ##) ##) more"));

    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(0)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("code", ERG(0)->text.daten, "Wrong identifier text");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(1)->art, "Falsche Gliedart");
    TEST_ANNAHME_TXTGL("more", ERG(1)->text.daten, "Wrong identifier text");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_test_dateiende(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("test"));

    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(0)->art, "Falsche Gliedart");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ENDE, ERG(1)->art, "Falsche Gliedart");

    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

void
lexer_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer, FILE* ausgabe)
{
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Einfache Glieder"), lexer_prüfer_einfache_glieder_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Zusammengesetzte Glieder"), lexer_prüfer_zusammengesetzte_glieder_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Zahlen"), lexer_prüfer_nummern_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Bezeichner"), lexer_prüfer_bezeichner_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Text"), lexer_prüfer_text_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Kommentare"), lexer_prüfer_test_kommentare, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Dateiende"), lexer_prüfer_test_dateiende, ausgabe);

    fprintf(ausgabe, "\n_prüfungsergebnis: %d/%d Prüfungen bestanden", prüfer->prüfungen_bestanden, prüfer->prüfungen_ausgeführt);
}

