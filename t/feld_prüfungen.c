#include "feld_prüfungen.h"

#include "makros.h"

#include "bis/definitionen.h"
#include "bis/feld.h"

Test_Daten
test_daten(g32 art, BIS_text_t name, void* zgr)
{
    Test_Daten erg = {
        .art = art,
        .name = name,
        .zgr = zgr
    };

    return erg;
}

Feld_Prüfer
feld_prüfer(void)
{
    Feld_Prüfer erg = {
        .prüfungen_bestanden = 0,
        .prüfungen_ausgeführt = 0
    };

    return erg;
}

void
feld_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Feld_Prüfer* prüfer, BIS_text_t name, Feld_Prüfung* prüfung, FILE* ausgabe)
{
    prüfer->prüfungen_ausgeführt += 1;
    fprintf(ausgabe, "Prüfung läuft: %.*s ... ", (int)name.größe, name.daten);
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

Prüfung_Ergebnis
feld_prüfer_g32_element_hinzufügen_prüfen(BIS_speicher_t *speicher, Feld_Prüfer *prüfer)
{
    BIS_Feld(g32) feld = bis_feld_g32(speicher);

    TEST_ANNAHME_GL_G32(0, feld.anzahl, "Falsche Anzahl der Elemente");
    TEST_ANNAHME_GL_G32(1, feld.anzahl_blöcke, "Falsche Anzahl der Blöcke");
    TEST_ANNAHME_IST_NICHT_NULL(feld.anfang, "anfang darf nicht NULL sein");

    bis_feld_g32_hinzufügen(speicher, &feld, 11);
    bis_feld_g32_hinzufügen(speicher, &feld, 12);
    bis_feld_g32_hinzufügen(speicher, &feld, 13);
    bis_feld_g32_hinzufügen(speicher, &feld, 14);
    bis_feld_g32_hinzufügen(speicher, &feld, 15);

    TEST_ANNAHME_GL_G32(5, feld.anzahl, "Falsche Anzahl der Elemente");
    TEST_ANNAHME_GL_G32(1, feld.anzahl_blöcke, "Falsche Anzahl der Blöcke");

    g32 e1 = bis_feld_g32_element(feld, 0);
    g32 e2 = bis_feld_g32_element(feld, 1);
    g32 e3 = bis_feld_g32_element(feld, 2);
    g32 e4 = bis_feld_g32_element(feld, 3);
    g32 e5 = bis_feld_g32_element(feld, 4);

    TEST_ANNAHME_GL_G32(11, e1, "Falscher Wert des Elements");
    TEST_ANNAHME_GL_G32(12, e2, "Falscher Wert des Elements");
    TEST_ANNAHME_GL_G32(13, e3, "Falscher Wert des Elements");
    TEST_ANNAHME_GL_G32(14, e4, "Falscher Wert des Elements");
    TEST_ANNAHME_GL_G32(15, e5, "Falscher Wert des Elements");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
feld_prüfer_zgr_element_hinzufügen_prüfen(BIS_speicher_t *speicher, Feld_Prüfer *prüfer)
{
    BIS_Feld(Test_Daten) feld = bis_feld_zgr(speicher, sizeof(Test_Daten));

    TEST_ANNAHME_GL_G32(0, feld.anzahl, "Falsche Anzahl der Elemente");
    TEST_ANNAHME_GL_G32(1, feld.anzahl_blöcke, "Falsche Anzahl der Blöcke");
    TEST_ANNAHME_IST_NICHT_NULL(feld.anfang, "anfang darf nicht NULL sein");

    Test_Daten td1 = test_daten(10, bis_text("element1"), NULL);
    Test_Daten td2 = test_daten(200, bis_text("element2"), &td1);
    Test_Daten td3 = test_daten(3000, bis_text("element3"), &td2);

    bis_feld_zgr_hinzufügen(speicher, &feld, &td1);
    bis_feld_zgr_hinzufügen(speicher, &feld, &td2);
    bis_feld_zgr_hinzufügen(speicher, &feld, &td3);

    TEST_ANNAHME_GL_G32(3, feld.anzahl, "Falsche Anzahl der Elemente");
    TEST_ANNAHME_GL_G32(1, feld.anzahl_blöcke, "Falsche Anzahl der Blöcke");

    Test_Daten *e1 = (Test_Daten*)bis_feld_zgr_element(feld, 0);
    Test_Daten *e2 = (Test_Daten*)bis_feld_zgr_element(feld, 1);
    Test_Daten *e3 = (Test_Daten*)bis_feld_zgr_element(feld, 2);

    Test_Daten* etd1 = (Test_Daten*)e2->zgr;
    Test_Daten* etd2 = (Test_Daten*)e3->zgr;

    TEST_ANNAHME_IST_NICHT_NULL(e1, "Element darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(10, e1->art, "Falsche Art");
    TEST_ANNAHME_TXTGL("element1", e1->name.daten, "Falscher Name");
    TEST_ANNAHME_IST_NULL(e1->zgr, "Falscher Zeigerwert");

    TEST_ANNAHME_IST_NICHT_NULL(e2, "Element darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(200, e2->art, "Falsche Art");
    TEST_ANNAHME_TXTGL("element2", e2->name.daten, "Falscher Name");
    TEST_ANNAHME_IST_NICHT_NULL(e2->zgr, "Falscher Zeigerwert");
    TEST_ANNAHME_GL_G32(e1->art, etd1->art, "Falsche Art");
    TEST_ANNAHME_TXTGL(e1->name.daten, etd1->name.daten, "Falscher Name");
    TEST_ANNAHME_GL_G32((int)e1->zgr, (int)etd1->zgr, "Falscher Zeiger");

    TEST_ANNAHME_IST_NICHT_NULL(e3, "Element darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(3000, e3->art, "Falsche Art");
    TEST_ANNAHME_TXTGL("element3", e3->name.daten, "Falscher Name");
    TEST_ANNAHME_IST_NICHT_NULL(e3->zgr, "Falscher Zeigerwert");
    TEST_ANNAHME_GL_G32(e2->art, etd2->art, "Falsche Art");
    TEST_ANNAHME_TXTGL(e2->name.daten, etd2->name.daten, "Falscher Name");
    TEST_ANNAHME_GL_G32((int)e2->zgr, (int)etd2->zgr, "Falscher Zeiger");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
feld_prüfer_g32_element_am_anfang_hinzufügen_prüfen(BIS_speicher_t *speicher, Feld_Prüfer *prüfer)
{
    BIS_Feld(g32) feld = bis_feld_g32(speicher);

    bis_feld_g32_hinzufügen(speicher, &feld, 10);
    bis_feld_g32_hinzufügen(speicher, &feld, 20);
    bis_feld_g32_hinzufügen(speicher, &feld, 30);

    g32 neues_element = 5;
    bis_feld_zgr_am_anfang_hinzufügen(speicher, &feld, &neues_element);

    TEST_ANNAHME_GL_G32(4, feld.anzahl, "Falsche Anzahl der Elemente");

    g32 e0 = bis_feld_g32_element(feld, 0);
    g32 e1 = bis_feld_g32_element(feld, 1);
    g32 e2 = bis_feld_g32_element(feld, 2);
    g32 e3 = bis_feld_g32_element(feld, 3);

    TEST_ANNAHME_GL_G32(5, e0, "Falscher Wert am Anfang");
    TEST_ANNAHME_GL_G32(10, e1, "Falscher Wert an Position 1");
    TEST_ANNAHME_GL_G32(20, e2, "Falscher Wert an Position 2");
    TEST_ANNAHME_GL_G32(30, e3, "Falscher Wert an Position 3");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
feld_prüfer_zgr_element_am_anfang_hinzufügen_prüfen(BIS_speicher_t *speicher, Feld_Prüfer *prüfer)
{
    BIS_Feld(Test_Daten) feld = bis_feld_zgr(speicher, sizeof(Test_Daten));

    Test_Daten td1 = test_daten(10, bis_text("element1"), NULL);
    Test_Daten td2 = test_daten(20, bis_text("element2"), NULL);

    bis_feld_zgr_hinzufügen(speicher, &feld, &td1);
    bis_feld_zgr_hinzufügen(speicher, &feld, &td2);

    Test_Daten td0 = test_daten(5, bis_text("element0"), NULL);
    bis_feld_zgr_am_anfang_hinzufügen(speicher, &feld, &td0);

    TEST_ANNAHME_GL_G32(3, feld.anzahl, "Falsche Anzahl der Elemente");

    Test_Daten *e0 = (Test_Daten*)bis_feld_zgr_element(feld, 0);
    Test_Daten *e1 = (Test_Daten*)bis_feld_zgr_element(feld, 1);
    Test_Daten *e2 = (Test_Daten*)bis_feld_zgr_element(feld, 2);

    TEST_ANNAHME_GL_G32(5, e0->art, "Falscher Wert am Anfang");
    TEST_ANNAHME_TXTGL("element0", e0->name.daten, "Falscher Name am Anfang");

    TEST_ANNAHME_GL_G32(10, e1->art, "Falscher Wert an Position 1");
    TEST_ANNAHME_TXTGL("element1", e1->name.daten, "Falscher Name an Position 1");

    TEST_ANNAHME_GL_G32(20, e2->art, "Falscher Wert an Position 2");
    TEST_ANNAHME_TXTGL("element2", e2->name.daten, "Falscher Name an Position 2");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
feld_prüfer_g32_am_anfang_block_überlauf_prüfen(BIS_speicher_t *speicher, Feld_Prüfer *prüfer)
{
    BIS_Feld(g32) feld = bis_feld_g32(speicher);

    for (g32 i = 0; i < BIS_FELD_BLOCK_MAX_ANZAHL; i++)
    {
        g32 wert = i + 1;
        bis_feld_zgr_hinzufügen(speicher, &feld, &wert);
    }

    TEST_ANNAHME_GL_G32(BIS_FELD_BLOCK_MAX_ANZAHL, feld.anzahl, "Falsche Anzahl vor am_anfang");
    TEST_ANNAHME_GL_G32(1, feld.anzahl_blöcke, "Falsche Anzahl Blöcke vor am_anfang");

    g32 neues_element = 999;
    bis_feld_zgr_am_anfang_hinzufügen(speicher, &feld, &neues_element);

    g32 e0 = bis_feld_g32_element(feld, 0);
    TEST_ANNAHME_GL_G32(999, e0, "Falscher Wert am Anfang nach Blocküberlauf");

    return prüfung_ergebnis_erfolg();
}

void feld_prüfer_alle_prüfungen_ausführen(BIS_speicher_t *speicher, Feld_Prüfer *prüfer, FILE *ausgabe)
{
    feld_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("G32 Elemente hinzufügen"), feld_prüfer_g32_element_hinzufügen_prüfen, ausgabe);
    feld_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Zeiger Elemente hinzufügen"), feld_prüfer_zgr_element_hinzufügen_prüfen, ausgabe);
    feld_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("G32 Element am Anfang hinzufügen"), feld_prüfer_g32_element_am_anfang_hinzufügen_prüfen, ausgabe);
    feld_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Zeiger Element am Anfang hinzufügen"), feld_prüfer_zgr_element_am_anfang_hinzufügen_prüfen, ausgabe);
    feld_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("G32 am Anfang mit Blocküberlauf"), feld_prüfer_g32_am_anfang_block_überlauf_prüfen, ausgabe);
}
