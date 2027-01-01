#include "text_prüfungen.h"

Text_Prüfer
text_prüfer(void)
{
    Text_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

void
text_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Text_Prüfer* prüfer, BIS_text_t name, Text_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(speicher, prüfer));
}

void
text_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Text_Prüfer* prüfer, FILE* ausgabe)
{
    text_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Textinitialisierung"), text_prüfer_initialisierung_prüfen, ausgabe);
    text_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Textvergleich"), text_prüfer_vergleich_prüfen, ausgabe);
    text_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("UTF-8 Vergleich und ungültige Bytes"), text_prüfer_utf8_vergleich_und_ungültig_prüfen, ausgabe);
}

Prüfung_Ergebnis
text_prüfer_initialisierung_prüfen(BIS_speicher_t* speicher, Text_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_text_t txt = bis_text("üxy🎂z");

    TEST_ANNAHME_IST_NICHT_NULL(txt.daten, "Daten dürfen nicht NULL sein");
    TEST_ANNAHME_UNGL_G32(0, (int)txt.länge, "Länge darf nicht 0 sein");
    TEST_ANNAHME_UNGL_G32(0, (int)txt.größe, "Größe darf nicht 0 sein");
    TEST_ANNAHME_GL_G32(5, (int)txt.länge, "Länge ist nicht korrekt");
    TEST_ANNAHME_GL_G32(9, (int)txt.größe, "Größe ist nicht korrekt");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
text_prüfer_vergleich_prüfen(BIS_speicher_t* speicher, Text_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_text_t t1 = bis_text("abc");
    BIS_text_t t2 = bis_text("xyz");
    BIS_text_t t3 = bis_text("xyz");

    TEST_ANNAHME_IST_NICHT_NULL(t1.daten, "Daten dürfen nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(t2.daten, "Daten dürfen nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(t3.daten, "Daten dürfen nicht NULL sein");

    TEST_ANNAHME_TXT_UNGL(t1.daten, t2.daten, "Text darf nicht gleich sein");
    TEST_ANNAHME_TXTGL(t2.daten, t3.daten, "Text muss gleich sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
text_prüfer_utf8_vergleich_und_ungültig_prüfen(BIS_speicher_t* speicher, Text_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    TEST_ANNAHME_TXT_UNGL("ä", "ö", "Umlaute ä und ö dürfen nicht gleich sein");
    TEST_ANNAHME_TXT_UNGL("ä", "ü", "Umlaute ä und ü dürfen nicht gleich sein");
    TEST_ANNAHME_TXT_UNGL("größe", "größx", "Mehrbyte-Strings mit gleichem Präfix dürfen nicht gleich sein");
    TEST_ANNAHME_TXTGL("größe", "größe", "Identische UTF-8-Strings müssen gleich sein");
    TEST_ANNAHME_TXTGL("😈", "😈", "Identische Emojis müssen gleich sein");
    TEST_ANNAHME_TXT_UNGL("😈", "🙉", "Verschiedene Emojis dürfen nicht gleich sein");

    char kaputt[] = { (char)0x80, (char)0xFF, (char)0xC3, '\0' };
    BIS_text_t t = bis_text(kaputt);
    TEST_ANNAHME_GL_G32(3, (g32)t.größe, "Byte-Größe bei ungültigem UTF-8 falsch");
    TEST_ANNAHME_GL_G32(3, (g32)t.länge, "Länge bei ungültigem UTF-8 darf nicht hängen");

    // Acht Bytes ASCII zählen auf einmal: davor, dahinter und dazwischen steht anderes
    BIS_text_t lang = bis_text("0123456789abcdefä01234567€0123456😈0123456789");
    TEST_ANNAHME_GL_G32(44, (g32)lang.länge, "Länge eines langen Texts mit Umlaut, Euro und Emoji falsch");
    lang.größe -= 11; // mitten im Emoji
    TEST_ANNAHME_GL_G32(36, (g32)bis_text_länge(lang), "Ein abgeschnittenes Zeichen zählt je Byte");

    g8 schritt = 0;
    g32 cp = bis_text_utf8_dekodieren(t, &schritt);
    TEST_ANNAHME_GL_G32(0xFFFD, cp, "Ungültiges UTF-8 muss U+FFFD liefern");
    TEST_ANNAHME_GL_G32(1, schritt, "Ungültiges UTF-8 muss 1 Byte vorrücken");

    return prüfung_ergebnis_erfolg();
}
