#include "lexer_prüfungen.h"

#include "bis/feld.h"
#include "spf/lexer.h"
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
    SPF_lexer_t* lexer = spf_lexer(schöpfer->fspeicher, bis_text("test.txt"), eingabe);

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
    lexer_prüfer_ausführen(schöpfer, prüfer, bis_text("Syntaxdatei für Neovim"), lexer_prüfer_syntaxdatei_prüfen, ausgabe);

    fprintf(ausgabe, "\n_prüfungsergebnis: %d/%d Prüfungen bestanden", prüfer->prüfungen_bestanden, prüfer->prüfungen_ausgeführt);
}

