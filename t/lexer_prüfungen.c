#include "lexer_prüfungen.h"

#include "bis/feld.h"
#include "spf/lexer.h"
#include "spf/syntax.h"
#include "spf/syntaxdatei.h"
#include "spf/schlüsselwörter.h"
#include "spf/datentypen.h"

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
    (void)lt;
    SPF_lexer_t* lexer = spf_lexer(schöpfer->fspeicher, bis_text("test.sss"), eingabe);

    BIS_Feld(SPF_glied_t) erg = spf_lexer_starten(schöpfer, lexer, 0);

    return erg;
}

void
lexer_prüfer_aufräumen(Lexer_Prüfer* lt, BIS_Feld(SPF_glied_t)* glieder)
{
    (void)lt;
    bis_feld_leeren(glieder);
}

void
lexer_prüfer_ausführen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer, BIS_text_t name, Lexer_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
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
    TEST_ANNAHME_TXTGL("Escaped \" Quote", ERG(1)->text.daten, "Wrong text content");
    // Die Spanne umfasst die Anführungszeichen (sss-qmig)
    TEST_ANNAHME_GL_G32(0, ERG(0)->spanne.von.versatz, "Anfang mit »");
    TEST_ANNAHME_GL_G32((g32)strlen("»Hallo Welt«"), ERG(0)->spanne.bis.versatz, "Ende mit «");
    TEST_ANNAHME_GL_G32((g32)strlen("»Hallo Welt« "), ERG(1)->spanne.von.versatz, "Anfang des zweiten Texts");
    TEST_ANNAHME_GL_G32((g32)strlen("»Escaped \\\" Quote«"), ERG(1)->spanne.länge, "Länge des zweiten Texts");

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

Prüfung_Ergebnis
lexer_prüfer_exakte_spannen_und_operatoren_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("+ += -= *= := %= ~ -> .. ∨ ∧ ¬ 42 3,14"));

    TEST_ANNAHME_GL_G32(15, bis_feld_anzahl(erg), "Falsche Anzahl Glieder");
    TEST_ANNAHME_TXTGL("+", ERG(0)->text.daten, "Text fuer '+' falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG_PLUS, ERG(1)->art, "Falscher Typ +=");
    TEST_ANNAHME_TXTGL("+=", ERG(1)->text.daten, "Text fuer '+=' falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG_MINUS, ERG(2)->art, "Falscher Typ -=");
    TEST_ANNAHME_TXTGL("-=", ERG(2)->text.daten, "Text fuer '-=' falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG_STERN, ERG(3)->art, "Falscher Typ *=");
    TEST_ANNAHME_TXTGL("*=", ERG(3)->text.daten, "Text fuer '*=' falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG_DOPPELPUNKT, ERG(4)->art, "Falscher Typ :=");
    TEST_ANNAHME_TXTGL(":=", ERG(4)->text.daten, "Text fuer ':=' falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ZUWEISUNG_PROZENT, ERG(5)->art, "Falscher Typ %=");
    TEST_ANNAHME_TXTGL("%=", ERG(5)->text.daten, "Text fuer '%=' falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_TILDE, ERG(6)->art, "Falscher Typ ~");
    TEST_ANNAHME_TXTGL("~", ERG(6)->text.daten, "Text fuer '~' falsch");
    TEST_ANNAHME_TXTGL("->", ERG(7)->text.daten, "Text fuer '->' falsch");
    TEST_ANNAHME_TXTGL("..", ERG(8)->text.daten, "Text fuer '..' falsch");
    TEST_ANNAHME_TXTGL("∨", ERG(9)->text.daten, "Text fuer '∨' falsch");
    TEST_ANNAHME_TXTGL("∧", ERG(10)->text.daten, "Text fuer '∧' falsch");
    TEST_ANNAHME_TXTGL("¬", ERG(11)->text.daten, "Text fuer '¬' falsch");
    TEST_ANNAHME_TXTGL("42", ERG(12)->text.daten, "Text fuer '42' falsch");
    TEST_ANNAHME_TXTGL("3,14", ERG(13)->text.daten, "Text fuer '3,14' falsch");

    lexer_prüfer_aufräumen(prüfer, &erg);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_zahlen_unterstriche_und_escapes_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer,
        prüfer,
        bis_text("1_000 3,1_4 2b0101_1111 16bFF_01 »a\\nb\\tc«"));

    TEST_ANNAHME_GL_G32(6, bis_feld_anzahl(erg), "Falsche Anzahl Glieder");
    TEST_ANNAHME_GL_G32(1000, ERG(0)->gz.wert, "1_000 Wert falsch");
    TEST_ANNAHME(fabs(3.14f - ERG(1)->dz.wert) < 0.001f, "3,1_4 Wert falsch");
    TEST_ANNAHME_GL_G32(2, ERG(2)->gz.basis, "Basis 2 falsch");
    TEST_ANNAHME_GL_G32(0x5F, ERG(2)->gz.wert, "2b0101_1111 Wert falsch");
    TEST_ANNAHME_GL_G32(16, ERG(3)->gz.basis, "Basis 16 falsch");
    TEST_ANNAHME_GL_G32(0xFF01, ERG(3)->gz.wert, "16bFF_01 Wert falsch");
    TEST_ANNAHME_TXTGL("a\nb\tc", ERG(4)->text.daten, "Escape-Dekodierung falsch");

    lexer_prüfer_aufräumen(prüfer, &erg);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_diagnosen_und_interning_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    // Interning: zwei identische Bezeichner teilen dieselbe Adresse
    BIS_Feld(SPF_glied_t) gl = lexer_prüfer_lex(schöpfer, prüfer, bis_text("größe größe"));
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(gl), "Falsche Anzahl Glieder");
    TEST_ANNAHME_GL_ZGR(((SPF_glied_t*)bis_feld_zgr_element(gl, 0))->text.daten,
                        ((SPF_glied_t*)bis_feld_zgr_element(gl, 1))->text.daten,
                        "Identische Bezeichner muessen interniert denselben Zeiger teilen");

    // Großes ẞ und weitere lateinische Buchstaben mit Akzenten (U+1E00 bis U+1EFF)
    gl = lexer_prüfer_lex(schöpfer, prüfer, bis_text("GRÖẞE ẞ_1 @ẞ Việt"));
    TEST_ANNAHME_GL_G32(5, bis_feld_anzahl(gl), "Jeder Name ist ein Glied");
    for (g32 i = 0; i < 4; ++i)
    {
        TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ((SPF_glied_t*)bis_feld_zgr_element(gl, i))->art, "Bezeichner erwartet");
    }
    TEST_ANNAHME_TXTGL("GRÖẞE", ((SPF_glied_t*)bis_feld_zgr_element(gl, 0))->text.daten, "Name vollständig");

    // Ungeschlossener String -> Diagnose, kein Haenger
    SPF_lexer_t* l1 = spf_lexer(schöpfer->pspeicher, bis_text("u.sss"), bis_text("»offen"));
    spf_lexer_starten(schöpfer, l1, 0);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldungen(l1->diagnostik), "Ungeschlossener String muss Diagnose melden");

    // Ungeschlossener Blockkommentar -> Diagnose, kein Haenger
    SPF_lexer_t* l2 = spf_lexer(schöpfer->pspeicher, bis_text("k.sss"), bis_text("##( offen"));
    spf_lexer_starten(schöpfer, l2, 0);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldungen(l2->diagnostik), "Ungeschlossener Kommentar muss Diagnose melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lexer_prüfer_bereich_und_eskapiert_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(
        schöpfer, prüfer, bis_text("0..10 0..=10 @wert @sonst @ 1"));

    // 0, .., 10, 0, ..=, 10, @wert, @sonst, @, 1, EOF = 11 Glieder
    TEST_ANNAHME_GL_G32(11, bis_feld_anzahl(erg), "Falsche Anzahl Glieder");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PUNKT_PUNKT, ERG(1)->art, ".. erwartet");
    TEST_ANNAHME_GL_G32(SPF_GLIED_PUNKT_PUNKT_GLEICH, ERG(4)->art, "..= erwartet");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(6)->art, "@wert muss Bezeichner sein");
    TEST_ANNAHME_GL_G32(1, ERG(6)->ist_eskapiert, "@wert muss ist_eskapiert=1 haben");
    TEST_ANNAHME_TXTGL("wert", ERG(6)->text.daten, "@wert Text muss 'wert' sein");
    TEST_ANNAHME_GL_G32(SPF_GLIED_BEZEICHNER, ERG(7)->art, "@sonst muss Bezeichner sein");
    TEST_ANNAHME_GL_G32(1, ERG(7)->ist_eskapiert, "@sonst muss ist_eskapiert=1 haben");
    TEST_ANNAHME_TXTGL("sonst", ERG(7)->text.daten, "@sonst Text muss 'sonst' sein");
    TEST_ANNAHME_GL_G32(SPF_GLIED_KLAMMERAFFE, ERG(8)->art, "Alleinstehendes @ muss Klammeraffe sein");

    lexer_prüfer_aufräumen(prüfer, &erg);
    return prüfung_ergebnis_erfolg();
}

// Wahr, wenn 'wort' als ganzes Wort in einer 'syn keyword'- oder Direktiven-Zeile steht.
static w32
lexer_prüfer_syntaxdatei_enthält(const char* inhalt, const char* anfang, const char* wort)
{
    size_t länge = strlen(wort);
    for (const char* zeile = strstr(inhalt, anfang); zeile != NULL; zeile = strstr(zeile + 1, anfang))
    {
        const char* ende = strchr(zeile, '\n');
        for (const char* f = strstr(zeile, wort); f != NULL && ende != NULL && f < ende; f = strstr(f + 1, wort))
        {
            w32 links = f[-1] == ' ' || f[-1] == '(' || f[-1] == '|';
            w32 rechts = f[länge] == ' ' || f[länge] == '\n' || f[länge] == '\\';
            if (links && rechts)
            {
                return true;
            }
        }
    }
    return false;
}

Prüfung_Ergebnis
lexer_prüfer_syntaxdatei_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_json_schreiber_t puffer;
    bis_json_schreiber_init(&puffer, schöpfer->bs);
    spf_syntaxdatei_vim(&puffer);
    const char* inhalt = bis_json_schreiber_text(&puffer).daten;

    const char* fehlt = NULL;
#define PRÜFE_WORT(NAME, WORT, KATEGORIE, DIREKTIVE)                                                          \
    if ((KATEGORIE) != SPF_WORT_NUR_DIREKTIVE &&                                                              \
        !lexer_prüfer_syntaxdatei_enthält(inhalt, "syn keyword ", WORT)) { fehlt = WORT; }                     \
    if ((DIREKTIVE) && !lexer_prüfer_syntaxdatei_enthält(inhalt, "syn match sssDirektive ", WORT)) { fehlt = WORT; }
#define PRÜFE_TYP(NAME, ART, MERKMALE, GRÖSSE) \
    if (!lexer_prüfer_syntaxdatei_enthält(inhalt, "syn keyword sssDatentyp ", #NAME)) { fehlt = #NAME; }
    SPF_SCHLÜSSELWÖRTER(PRÜFE_WORT)
    SPF_SYSTEM_DATENTYPEN(PRÜFE_TYP)
#undef PRÜFE_WORT
#undef PRÜFE_TYP

    w32 nur_direktive_ist_kein_wort = !lexer_prüfer_syntaxdatei_enthält(inhalt, "syn keyword ", "lade");
    w32 abgeschlossen = strstr(inhalt, "let b:current_syntax = \"sss\"\n") != NULL;
    bis_json_schreiber_zerstören(&puffer);

    TEST_ANNAHME(fehlt == NULL, "Wort fehlt in der erzeugten Syntaxdatei");
    TEST_ANNAHME(nur_direktive_ist_kein_wort, "'lade' darf nur als Direktive vorkommen");
    TEST_ANNAHME(abgeschlossen, "Syntaxdatei ist unvollständig");
    return prüfung_ergebnis_erfolg();
}

static w32
lexer_prüfer_json_feld_enthält(const BIS_json_wert_t* feld, const char* gesucht)
{
    g64 anz = bis_json_feld_anzahl(feld);
    for (g64 i = 0; i < anz; ++i)
    {
        BIS_text_t t = bis_json_text_wert(bis_json_feld_element(feld, i));
        if (bis_text_ist_gleich(t, bis_text((char*)gesucht)))
        {
            return true;
        }
    }
    return false;
}

static const char*
lexer_prüfer_kategorie_json_name(SPF_wort_kategorie_e kategorie)
{
    switch (kategorie)
    {
        case SPF_WORT_BEDINGUNG:      return "bedingung";
        case SPF_WORT_SCHLEIFE:       return "schleife";
        case SPF_WORT_SPRUNG:         return "sprung";
        case SPF_WORT_ANWEISUNG:      return "anweisung";
        case SPF_WORT_TYPDEKLARATION: return "typdeklaration";
        case SPF_WORT_DEKLARATION:    return "deklaration";
        case SPF_WORT_ZUSATZ:         return "zusatz";
        case SPF_WORT_SELBST:         return "selbst";
        case SPF_WORT_DATENTYP:       return "datentyp";
        case SPF_WORT_WAHRHEIT:       return "wahrheit";
        case SPF_WORT_KONSTANTE:      return "konstante";
        case SPF_WORT_NUR_DIREKTIVE:  return NULL;
    }
    return NULL;
}

Prüfung_Ergebnis
lexer_prüfer_syntaxdatei_json_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    (void)prüfer;
    spf_syntaxdatei_json(NULL);

    BIS_json_schreiber_t puffer;
    bis_json_schreiber_init(&puffer, schöpfer->bs);
    spf_syntaxdatei_json(&puffer);
    BIS_text_t inhalt = bis_json_schreiber_text(&puffer);

    w32 ok = false;
    BIS_json_wert_t* wurzel = bis_json_parsen(schöpfer->pspeicher, inhalt, &ok);
    bis_json_schreiber_zerstören(&puffer);

    TEST_ANNAHME(ok && wurzel != NULL && wurzel->art == BIS_JSON_OBJEKT, "JSON-Syntaxausgabe muss gültiges JSON-Objekt sein");
    TEST_ANNAHME(
        bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(wurzel, "sprache")), bis_text("sss")),
        "Feld 'sprache' muss 'sss' sein");

    BIS_json_wert_t* sw = bis_json_objekt_feld(wurzel, "schlüsselwörter");
    BIS_json_wert_t* datentypen = bis_json_objekt_feld(wurzel, "datentypen");
    BIS_json_wert_t* direktiven = bis_json_objekt_feld(wurzel, "direktiven");
    BIS_json_wert_t* operatoren = bis_json_objekt_feld(wurzel, "operatoren");
    BIS_json_wert_t* kommentare = bis_json_objekt_feld(wurzel, "kommentare");
    BIS_json_wert_t* texte = bis_json_objekt_feld(wurzel, "texte");
    BIS_json_wert_t* zahlen = bis_json_objekt_feld(wurzel, "zahlen");
    BIS_json_wert_t* präfixe = bis_json_objekt_feld(wurzel, "präfixe");

    TEST_ANNAHME(sw != NULL && sw->art == BIS_JSON_OBJEKT, "Feld 'schlüsselwörter' muss ein Objekt sein");
    TEST_ANNAHME(datentypen != NULL && datentypen->art == BIS_JSON_FELD, "Feld 'datentypen' muss ein Feld sein");
    TEST_ANNAHME(direktiven != NULL && direktiven->art == BIS_JSON_FELD, "Feld 'direktiven' muss ein Feld sein");
    TEST_ANNAHME(operatoren != NULL && operatoren->art == BIS_JSON_FELD, "Feld 'operatoren' muss ein Feld sein");
    TEST_ANNAHME(kommentare != NULL && kommentare->art == BIS_JSON_OBJEKT, "Feld 'kommentare' muss ein Objekt sein");
    TEST_ANNAHME(texte != NULL && texte->art == BIS_JSON_FELD, "Feld 'texte' muss ein Feld sein");
    TEST_ANNAHME(zahlen != NULL && zahlen->art == BIS_JSON_OBJEKT, "Feld 'zahlen' muss ein Objekt sein");
    TEST_ANNAHME(präfixe != NULL && präfixe->art == BIS_JSON_OBJEKT, "Feld 'präfixe' muss ein Objekt sein");

    const char* fehlt = NULL;
    const char* unerwartet = NULL;
#define PRÜFE_JSON_WORT(NAME, WORT, KATEGORIE, DIREKTIVE)                                                     \
    {                                                                                                         \
        const char* kat_name = lexer_prüfer_kategorie_json_name(KATEGORIE);                                   \
        if (kat_name != NULL)                                                                                 \
        {                                                                                                     \
            BIS_json_wert_t* kat_feld = bis_json_objekt_feld(sw, kat_name);                                   \
            if (!lexer_prüfer_json_feld_enthält(kat_feld, WORT)) { fehlt = WORT; }                            \
        }                                                                                                     \
        else                                                                                                  \
        {                                                                                                     \
            for (n64 pi = 0; pi < bis_sf_anzahl(&sw->paare); ++pi)                                            \
            {                                                                                                 \
                const BIS_json_objekt_paar_t* p = bis_sf_element(&sw->paare, pi);                             \
                if (lexer_prüfer_json_feld_enthält(p->wert, WORT)) { unerwartet = WORT; }                     \
            }                                                                                                 \
        }                                                                                                     \
        w32 in_dir = lexer_prüfer_json_feld_enthält(direktiven, WORT);                                        \
        if ((DIREKTIVE) && !in_dir) { fehlt = WORT; }                                                         \
        if (!(DIREKTIVE) && in_dir) { unerwartet = WORT; }                                                    \
    }
#define PRÜFE_JSON_TYP(NAME, ART, MERKMALE, GRÖSSE)                                                           \
    if (!lexer_prüfer_json_feld_enthält(datentypen, #NAME)) { fehlt = #NAME; }                                \
    if (lexer_prüfer_json_feld_enthält(bis_json_objekt_feld(sw, "datentyp"), #NAME)) { unerwartet = #NAME; }
    SPF_SCHLÜSSELWÖRTER(PRÜFE_JSON_WORT)
    SPF_SYSTEM_DATENTYPEN(PRÜFE_JSON_TYP)
#undef PRÜFE_JSON_WORT
#undef PRÜFE_JSON_TYP

    TEST_ANNAHME(fehlt == NULL, "Wort, Direktive oder Datentyp fehlt in der JSON-Syntaxausgabe");
    TEST_ANNAHME(unerwartet == NULL, "Unerwarteter Eintrag in Schlüsselwörtern oder Direktiven");

    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "||"), "Operator '||' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "->"), "Operator '->' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "..="), "Operator '..=' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "+%"), "Operator '+%' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "∧"), "Operator '∧' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "∨"), "Operator '∨' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "¬"), "Operator '¬' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, ":"), "Operator ':' fehlt");
    TEST_ANNAHME(lexer_prüfer_json_feld_enthält(operatoren, "/"), "Operator '/' fehlt");

    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(kommentare, "zeile")), bis_text("##")), "Zeilenkommentar falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(kommentare, "block_anfang")), bis_text("##(")), "Blockkommentar-Anfang falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(kommentare, "block_ende")), bis_text("##)")), "Blockkommentar-Ende falsch");
    TEST_ANNAHME(bis_json_bool_wert(bis_json_objekt_feld(kommentare, "block_verschachtelbar"), false) == true, "Blockkommentar muss verschachtelbar sein");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(kommentare, "aktive_zeile")), bis_text("##>")), "Aktive Zeile im Blockkommentar falsch");

    TEST_ANNAHME_GL_G32(2, (g32)bis_json_feld_anzahl(texte), "Es müssen zwei Textbegrenzungen beschrieben sein");
    BIS_json_wert_t* text0 = bis_json_feld_element(texte, 0);
    BIS_json_wert_t* text1 = bis_json_feld_element(texte, 1);
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(text0, "anfang")), bis_text("»")), "Guillemet-Anfang falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(text0, "ende")), bis_text("«")), "Guillemet-Ende falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(text0, "escape")), bis_text("\\")), "Guillemet-Escape falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(text1, "anfang")), bis_text("\"")), "Anführungszeichen-Anfang falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(text1, "ende")), bis_text("\"")), "Anführungszeichen-Ende falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(text1, "escape")), bis_text("\\")), "Anführungszeichen-Escape falsch");

    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(zahlen, "dezimaltrenner")), bis_text(",")), "Dezimaltrenner falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(zahlen, "basistrenner")), bis_text("b")), "Basistrenner falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(zahlen, "zifferntrenner")), bis_text("_")), "Zifferntrenner falsch");

    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(präfixe, "direktive")), bis_text("#")), "Direktiven-Präfix falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(präfixe, "comptime")), bis_text("#!")), "Comptime-Präfix falsch");
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(präfixe, "escape")), bis_text("@")), "Escape-Präfix falsch");

    return prüfung_ergebnis_erfolg();
}

// Leerraum, Kommentare und Wörter überspringt der Lexer byteweise
Prüfung_Ergebnis
lexer_prüfer_läufe_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(schöpfer, prüfer, bis_text(
        "aÄb_1ß😈z \t\r\n## Kömmentar # mit ##( Raute\r\nx##(ä # ## ##( innen ##) »\n##) y## bis zum Ende"));
    TEST_ANNAHME_GL_G32(4, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern");
    TEST_ANNAHME(bis_text_ist_gleich(ERG(0)->text, bis_text("aÄb_1ß😈z")), "Wort aus ASCII, Umlauten und Emoji falsch");
    TEST_ANNAHME_GL_G32(13, ERG(0)->spanne.länge, "Spanne des Worts falsch");
    TEST_ANNAHME(bis_text_ist_gleich(ERG(1)->text, bis_text("x")), "Glied hinter dem Zeilenkommentar falsch");
    TEST_ANNAHME(bis_text_ist_gleich(ERG(2)->text, bis_text("y")), "Glied hinter dem Blockkommentar falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ENDE, ERG(3)->art, "Falsche Gliedart");
    TEST_ANNAHME(ERG(0)->spanne.von.quelle == ERG(3)->spanne.von.quelle, "Glieder einer Datei teilen sich die Quelle");
    TEST_ANNAHME(bis_text_ist_gleich(spf_stelle_datei(&ERG(3)->spanne.von), bis_text("test.sss")), "Datei der Stelle falsch");
    TEST_ANNAHME(memcmp(spf_spanne_daten(ERG(1)->spanne), "x##(", 4) == 0, "Quelltext der Stelle falsch");
    SPF_spanne_t nirgends = spf_spanne();
    TEST_ANNAHME(spf_stelle_datei(&nirgends.von).daten == NULL && spf_stelle_text(&nirgends.von).daten == NULL &&
        spf_stelle_eingefügt(&nirgends.von) == NULL, "Eine leere Stelle hat keine Quelle");
    SPF_quelle_position_t ort = spf_quelle_position(ERG(1)->spanne.von.quelle, ERG(1)->spanne.von.versatz);
    TEST_ANNAHME_GL_G32(3, ort.zeile, "Zeile aus einer Quelle ohne Tafel falsch");
    TEST_ANNAHME_GL_G32(1, ort.spalte_utf8, "Spalte aus einer Quelle ohne Tafel falsch");
    lexer_prüfer_aufräumen(prüfer, &erg);

    // Ein '\0' im Kommentar gilt als Dateiende, ein ungültiges Byte nicht
    char roh[] = "a ## x\xC3\n b ## \0\n c";
    BIS_text_t eingabe = { .daten = roh, .größe = (g64)sizeof(roh) - 1 };
    eingabe.länge = bis_text_länge(eingabe);
    erg = lexer_prüfer_lex(schöpfer, prüfer, eingabe);
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(erg), "Falsche Anzahl an Gliedern vor dem '\\0'");
    TEST_ANNAHME(bis_text_ist_gleich(ERG(1)->text, bis_text("b")), "Glied hinter dem ungültigen Byte falsch");
    TEST_ANNAHME_GL_G32(SPF_GLIED_ENDE, ERG(2)->art, "Falsche Gliedart");
    lexer_prüfer_aufräumen(prüfer, &erg);

    return prüfung_ergebnis_erfolg();
}

// Der Parser merkt sich den Block des letzten Glieds: Sprünge in beide Richtungen müssen dasselbe liefern
Prüfung_Ergebnis
lexer_prüfer_glied_an_stelle_prüfen(SPF_schöpfer_t* schöpfer, Lexer_Prüfer* prüfer)
{
    enum { PUNKTE = 3000 };
    char roh[PUNKTE + 1];
    memset(roh, '.', PUNKTE);
    for (g32 i = 1; i < PUNKTE; i += 2)
    {
        roh[i] = ';'; // zwei Punkte hintereinander wären ein Glied
    }
    roh[PUNKTE] = '\0';
    BIS_Feld(SPF_glied_t) erg = lexer_prüfer_lex(schöpfer, prüfer, bis_text(roh));
    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.sss"), erg);
    g32 anzahl = bis_feld_anzahl(erg);
    TEST_ANNAHME_GL_G32(PUNKTE + 1, anzahl, "Falsche Anzahl an Gliedern");

    const g32 schritte[] = { 1, -1, 7, 513, -511, 1999 };
    for (size_t s = 0; s < sizeof(schritte) / sizeof(schritte[0]); ++s)
    {
        g32 index = schritte[s] > 0 ? 0 : anzahl - 1;
        for (g32 i = 0; i < anzahl; ++i)
        {
            TEST_ANNAHME(spf_syn_glied_an(syntax, index) == bis_feld_zgr_element(erg, index), "Falsches Glied an der Stelle");
            index = (index + schritte[s] + anzahl) % anzahl;
        }
    }
    TEST_ANNAHME(spf_syn_glied_an(syntax, -1) == NULL, "Vor dem Anfang steht kein Glied");
    TEST_ANNAHME(spf_syn_glied_an(syntax, anzahl) == NULL, "Hinter dem Ende steht kein Glied");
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
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Exakte Spannen und Operatoren"), lexer_prüfer_exakte_spannen_und_operatoren_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Zahlen Unterstriche und Escapes"), lexer_prüfer_zahlen_unterstriche_und_escapes_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Lexer Diagnosen und Interning"), lexer_prüfer_diagnosen_und_interning_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Inklusivbereich ..= und @Escape"), lexer_prüfer_bereich_und_eskapiert_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Leerraum, Kommentare und Wörter am Stück"), lexer_prüfer_läufe_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Glied an beliebiger Stelle"), lexer_prüfer_glied_an_stelle_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Syntaxdatei für Neovim"), lexer_prüfer_syntaxdatei_prüfen, ausgabe);
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Syntaxdatei als JSON"), lexer_prüfer_syntaxdatei_json_prüfen, ausgabe);
}

