#include "segment_feld_prüfungen.h"

typedef struct QS_sf_punkt_t QS_sf_punkt_t;
struct QS_sf_punkt_t
{
    g32 x;
    g32 y;
    g64 kennung;
};

SegmentFeld_Prüfer
segment_feld_prüfer(void)
{
    SegmentFeld_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

static void
segment_feld_prüfer_ausführen(
    BIS_speicher_t* speicher,
    SegmentFeld_Prüfer* prüfer,
    BIS_text_t name,
    SegmentFeld_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(speicher, prüfer));
}

void
segment_feld_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer, FILE* ausgabe)
{
    segment_feld_prüfer_ausführen(speicher, prüfer, bis_text("SegmentFeld Grundlagen, Structs und Zeiger"), segment_feld_prüfer_grundlagen_und_typen_prüfen, ausgabe);
    segment_feld_prüfer_ausführen(speicher, prüfer, bis_text("SegmentFeld Segmentgrenzen bis 5000 Elemente"), segment_feld_prüfer_segmentgrenzen_und_grosse_menge_prüfen, ausgabe);
    segment_feld_prüfer_ausführen(speicher, prüfer, bis_text("SegmentFeld 100% Zeiger-Stabilität"), segment_feld_prüfer_zeiger_stabilität_prüfen, ausgabe);
    segment_feld_prüfer_ausführen(speicher, prüfer, bis_text("SegmentFeld Leeren, Recycling und OOB-Schutz"), segment_feld_prüfer_leeren_recycling_und_grenzen_prüfen, ausgabe);
}

Prüfung_Ergebnis
segment_feld_prüfer_grundlagen_und_typen_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Primitiver Typ (g32) inkl. Zero-Init ohne explizites bis_sf_init
    BIS_SegmentFeld(g32) zahlen = {0};
    TEST_ANNAHME_GL_G32(1, bis_sf_leer(&zahlen), "Neues SegmentFeld muss leer sein");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&zahlen), "Anzahl muss 0 sein");

    g32* p0 = bis_sf_hinzufügen(speicher, &zahlen, 10);
    g32* p1 = bis_sf_hinzufügen(speicher, &zahlen, 20);
    g32* p2 = bis_sf_anfügen(speicher, &zahlen);
    TEST_ANNAHME_IST_NICHT_NULL(p0, "Element 0 fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(p1, "Element 1 fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(p2, "Element 2 fehlt");
    TEST_ANNAHME_GL_G32(0, *p2, "Angefügter Slot muss genullt sein");
    *p2 = 30;

    TEST_ANNAHME_GL_G32(3, (g32)bis_sf_anzahl(&zahlen), "Anzahl muss 3 sein");
    TEST_ANNAHME_GL_G32(10, bis_sf_wert(&zahlen, 0), "Wert 0 falsch");
    TEST_ANNAHME_GL_G32(20, bis_sf_wert(&zahlen, 1), "Wert 1 falsch");
    TEST_ANNAHME_GL_G32(30, *bis_sf_letztes(&zahlen), "Letztes Element falsch");

    TEST_ANNAHME_GL_G32(1, bis_sf_entfernen_ende(&zahlen), "Entfernen am Ende fehlgeschlagen");
    TEST_ANNAHME_GL_G32(2, (g32)bis_sf_anzahl(&zahlen), "Anzahl nach Pop muss 2 sein");
    TEST_ANNAHME_GL_G32(20, *bis_sf_letztes(&zahlen), "Letztes Element nach Pop falsch");

    // 2. Struct by Value + Zeiger-SegmentFeld
    BIS_SegmentFeld(QS_sf_punkt_t) punkte = {0};
    bis_sf_init(&punkte);
    BIS_SegmentFeld(QS_sf_punkt_t*) punkt_zeiger = {0};
    bis_sf_init(&punkt_zeiger);

    QS_sf_punkt_t a = { .x = 3, .y = 4, .kennung = 1001 };
    QS_sf_punkt_t b = { .x = -7, .y = 9, .kennung = 2002 };

    QS_sf_punkt_t* za = bis_sf_hinzufügen(speicher, &punkte, a);
    QS_sf_punkt_t* zb = bis_sf_hinzufügen(speicher, &punkte, b);
    bis_sf_hinzufügen(speicher, &punkt_zeiger, za);
    bis_sf_hinzufügen(speicher, &punkt_zeiger, zb);

    TEST_ANNAHME(bis_sf_wert(&punkt_zeiger, 0) == za, "Zeiger-Element 0 stimmt nicht");
    TEST_ANNAHME(bis_sf_wert(&punkt_zeiger, 1) == zb, "Zeiger-Element 1 stimmt nicht");
    TEST_ANNAHME_GL_G32(2002, (g32)bis_sf_wert(&punkt_zeiger, 1)->kennung, "Struct-Feld über Zeiger falsch");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
segment_feld_prüfer_segmentgrenzen_und_grosse_menge_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_SegmentFeld(g32) feld = {0};
    bis_sf_init(&feld);

    const g32 anzahl = 5000;
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32* slot = bis_sf_hinzufügen(speicher, &feld, i * 3 + 7);
        TEST_ANNAHME_IST_NICHT_NULL(slot, "Hinzufügen fehlgeschlagen");
    }

    TEST_ANNAHME_GL_G32(anzahl, (g32)bis_sf_anzahl(&feld), "Gesamtanzahl falsch");
    // Segmente: 8 + 16 + 32 + 64 + 128 + 256 + 512 + 1024 + 2048 + 4096 = 8184 (10 Segmente)
    TEST_ANNAHME_GL_G32(10, (g32)feld.basis.anzahl_segmente, "Erwartete Anzahl Segmente für 5000 Elemente");
    TEST_ANNAHME_GL_G32(8184, (g32)bis_sf_kapazität(&feld), "Erwartete Gesamtkapazität nach 10 Segmenten");

    for (g32 i = 0; i < anzahl; ++i)
    {
        g32* e = bis_sf_element(&feld, i);
        TEST_ANNAHME_IST_NICHT_NULL(e, "Element darf nicht NULL sein");
        TEST_ANNAHME_GL_G32(i * 3 + 7, *e, "Elementwert an Segmentgrenze korrupt");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
segment_feld_prüfer_zeiger_stabilität_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_SegmentFeld(QS_sf_punkt_t) feld = {0};
    bis_sf_init(&feld);

    const g32 prüf_indizes[] = { 0, 7, 8, 23, 24, 55, 56, 120 };
    const g32 prüf_anzahl = (g32)(sizeof(prüf_indizes) / sizeof(prüf_indizes[0]));
    QS_sf_punkt_t* gemerkt[8] = {0};

    for (g32 i = 0; i < 200; ++i)
    {
        QS_sf_punkt_t p = { .x = i, .y = i * 2, .kennung = (g64)i * 100 };
        QS_sf_punkt_t* zgr = bis_sf_hinzufügen(speicher, &feld, p);
        for (g32 k = 0; k < prüf_anzahl; ++k)
        {
            if (prüf_indizes[k] == i)
            {
                gemerkt[k] = zgr;
            }
        }
    }

    // Weitere 2500 Elemente über mehrere neue Segmente hinzufügen
    for (g32 i = 200; i < 2700; ++i)
    {
        QS_sf_punkt_t p = { .x = i, .y = i * 2, .kennung = (g64)i * 100 };
        bis_sf_hinzufügen(speicher, &feld, p);
    }

    // Alle gemerkten Adressen müssen exakt identisch bleiben
    for (g32 k = 0; k < prüf_anzahl; ++k)
    {
        g32 idx = prüf_indizes[k];
        QS_sf_punkt_t* aktuell = bis_sf_element(&feld, idx);
        TEST_ANNAHME(gemerkt[k] == aktuell, "Zeiger-Stabilität nach Wachstum verletzt");
        TEST_ANNAHME_GL_G32(idx, gemerkt[k]->x, "Inhalt des stabilen Zeigers verändert");
        TEST_ANNAHME_GL_G32(idx * 100, (g32)gemerkt[k]->kennung, "Kennung des stabilen Zeigers verändert");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
segment_feld_prüfer_leeren_recycling_und_grenzen_prüfen(BIS_speicher_t* speicher, SegmentFeld_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_SegmentFeld(g32) feld = {0};
    bis_sf_init(&feld);

    TEST_ANNAHME_GL_G32(1, bis_sf_reservieren(speicher, &feld, 100), "Reservieren fehlgeschlagen");
    TEST_ANNAHME(bis_sf_kapazität(&feld) >= 100, "Kapazität nach Reservieren zu klein");
    n32 segmente_vorher = feld.basis.anzahl_segmente;

    for (g32 i = 0; i < 100; ++i)
    {
        bis_sf_hinzufügen(speicher, &feld, 999);
    }
    TEST_ANNAHME_GL_G32((g32)segmente_vorher, (g32)feld.basis.anzahl_segmente, "Reservierte Segmente sollten ausreichen");

    bis_sf_leeren(&feld);
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&feld), "Nach Leeren muss Anzahl 0 sein");
    TEST_ANNAHME(bis_sf_letztes(&feld) == NULL, "Letztes Element bei leerem Feld muss NULL sein");
    TEST_ANNAHME(bis_sf_element(&feld, 0) == NULL, "Zugriff auf Index 0 bei leerem Feld muss NULL liefern");

    // Recycelter Slot muss wieder genullt sein
    g32* neu = bis_sf_anfügen(speicher, &feld);
    TEST_ANNAHME_IST_NICHT_NULL(neu, "Anfügen nach Leeren fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, *neu, "Recycelter Slot muss genullt sein");
    TEST_ANNAHME_GL_G32((g32)segmente_vorher, (g32)feld.basis.anzahl_segmente, "Recycling darf keine neuen Segmente anlegen");

    // OOB-Zugriffe sicher abfangen
    TEST_ANNAHME(bis_sf_element(&feld, 1) == NULL, "OOB-Zugriff muss NULL zurückgeben");
    TEST_ANNAHME(bis_sf_element(&feld, 999999) == NULL, "Großer OOB-Zugriff muss NULL zurückgeben");

    return prüfung_ergebnis_erfolg();
}
