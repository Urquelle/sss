#include "stapel_prüfungen.h"

Stapel_Prüfer
stapel_prüfer(void)
{
    Stapel_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

void
stapel_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer, BIS_text_t name, Stapel_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(speicher, prüfer));
}

void
stapel_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer, FILE* ausgabe)
{
    stapel_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Stapel LIFO Reihenfolge"), stapel_prüfer_lifo_prüfen, ausgabe);
    stapel_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Stapel Wachstum ueber Kapazitaet"), stapel_prüfer_wachstum_prüfen, ausgabe);
    stapel_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Kette Elemente und Zaehler"), stapel_prüfer_kette_prüfen, ausgabe);
}

Prüfung_Ergebnis
stapel_prüfer_lifo_prüfen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_stapel_t stapel = bis_stapel(speicher, sizeof(g32));

    TEST_ANNAHME_IST_NULL(bis_stapel_schauen(&stapel), "Leerer Stapel muss NULL liefern");
    TEST_ANNAHME_IST_NULL(bis_stapel_raus(&stapel), "Pop auf leerem Stapel muss NULL liefern");

    g32 werte[] = { 10, 20, 30, 40 };
    for (g32 i = 0; i < 4; ++i)
    {
        bis_stapel_rein(speicher, &stapel, &werte[i]);
        g32* oben = (g32*)bis_stapel_schauen(&stapel);
        TEST_ANNAHME_IST_NICHT_NULL(oben, "Oberstes Element darf nicht NULL sein");
        TEST_ANNAHME_GL_G32(werte[i], *oben, "Schauen liefert falsches Element");
    }

    TEST_ANNAHME_GL_G32(4, stapel.anzahl_elemente, "Falsche Stapelanzahl");

    for (g32 i = 3; i >= 0; --i)
    {
        g32* wert = (g32*)bis_stapel_raus(&stapel);
        TEST_ANNAHME_IST_NICHT_NULL(wert, "Pop darf nicht NULL liefern");
        TEST_ANNAHME_GL_G32(werte[i], *wert, "LIFO-Reihenfolge verletzt");
    }

    TEST_ANNAHME_GL_G32(0, stapel.anzahl_elemente, "Stapel muss nach allen Pops leer sein");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stapel_prüfer_wachstum_prüfen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_stapel_t stapel = bis_stapel(speicher, sizeof(g32));
    g32 ziel_anzahl = BIS_STAPEL_ANZAHL_ELEMENTE + 64;

    for (g32 i = 0; i < ziel_anzahl; ++i)
    {
        bis_stapel_rein(speicher, &stapel, &i);
    }

    TEST_ANNAHME_GL_G32(ziel_anzahl, stapel.anzahl_elemente, "Falsche Anzahl nach Wachstum");

    for (g32 i = ziel_anzahl - 1; i >= 0; --i)
    {
        g32* wert = (g32*)bis_stapel_raus(&stapel);
        TEST_ANNAHME_IST_NICHT_NULL(wert, "Element nach Wachstum fehlt");
        TEST_ANNAHME_GL_G32(i, *wert, "Falscher Wert nach Stapel-Wachstum");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
stapel_prüfer_kette_prüfen(BIS_speicher_t* speicher, Stapel_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_kette_t kette;
    bis_kette_init(&kette);
    TEST_ANNAHME_GL_G32(0, (g32)bis_kette_anzahl_elemente(kette), "Neue Kette muss 0 Elemente haben");

    g32 a = 1;
    g32 b = 2;
    g32 c = 3;
    bis_kette_element_hinzufügen(speicher, &kette, &a);
    bis_kette_element_hinzufügen(speicher, &kette, &b);
    bis_kette_element_hinzufügen(speicher, &kette, &c);

    TEST_ANNAHME_GL_G32(3, (g32)bis_kette_anzahl_elemente(kette), "Kette muss 3 Elemente zaehlen");
    TEST_ANNAHME_IST_NICHT_NULL(kette.stamm, "Stamm darf nicht NULL sein");
    TEST_ANNAHME_IST_NULL(kette.stamm->vorgänger, "Stamm-Vorgaenger muss NULL sein");
    TEST_ANNAHME_IST_NULL(kette.ende->nachfolger, "Ende-Nachfolger muss NULL sein");

    g32 summe = 0;
    BIS_kette_eintrag_t* aktuell = kette.stamm;
    while (aktuell != NULL)
    {
        summe += *(g32*)aktuell->daten;
        aktuell = aktuell->nachfolger;
    }

    TEST_ANNAHME_GL_G32(6, summe, "Kette-Traversierung liefert falsche Summe");
    return prüfung_ergebnis_erfolg();
}
