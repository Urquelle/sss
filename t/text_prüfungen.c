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
    prüfer->prüfungen_ausgeführt += 1;
    fprintf(ausgabe, "Prüfung läuft: %s ... ", name.daten);

    if (prüfung(speicher, prüfer).erfolg == SSS_ERFOLG)
    {
        prüfer->prüfungen_bestanden += 1;
        fprintf(ausgabe, "ERFOLG\n");
    }
    else
    {
        fprintf(ausgabe, "FEHLSCHLAG\n");
    }
}

void
text_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Text_Prüfer* prüfer, FILE* ausgabe)
{
    text_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Textinitialisierung"), text_prüfer_initialisierung_prüfen, ausgabe);
    text_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Textvergleich"), text_prüfer_vergleich_prüfen, ausgabe);
}

Prüfung_Ergebnis
text_prüfer_initialisierung_prüfen(BIS_speicher_t* speicher, Text_Prüfer* prüfer)
{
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
