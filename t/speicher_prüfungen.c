#include "speicher_prüfungen.h"
#include "makros.h"

Speicher_Prüfer
speicher_prüfer(void)
{
    Speicher_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

void
speicher_prüfer_prüfung_ausführen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer, BIS_text_t name, Speicher_Prüfung* prüfung, FILE* ausgabe)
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
speicher_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer, FILE* ausgabe)
{
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicherinitialisierung"), speicher_prüfer_initialisierung_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher anfordern"), speicher_prüfer_anfordern_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher freigeben"), speicher_prüfer_freigeben_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher freigeben"), speicher_prüfer_zurücksetzen_prüfen, ausgabe);
}

Prüfung_Ergebnis
speicher_prüfer_initialisierung_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    g32 erwartet = (g32)sp.anfang;
    g32 erhalten = (g32)sp.ende;

    TEST_ANNAHME_IST_NICHT_NULL(sp.ende, "Speicherblock darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(sp.anfang, "Speicherblock darf nicht NULL sein");
    TEST_ANNAHME_GL_G32(erwartet, erhalten, "Zeiger müssen gleich sein");

    TEST_ANNAHME_IST_NICHT_NULL(sp.Anfordern, "Anfordern darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(sp.Freigeben, "Freigeben darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(sp.Zurücksetzen, "Zurücksetzen darf nicht NULL sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_anfordern_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    g32 verwendet_vorher = sp.anfang->verwendet;
    sp.Anfordern(&sp, sizeof(int));
    g32 verwendet_nachher = sp.anfang->verwendet;

    g32 erwartet = (int)bis_speicher_größe_ausgerichtet(sizeof(int));
    g32 erhalten = verwendet_nachher - verwendet_vorher;

    TEST_ANNAHME_GL_G32(erwartet, erhalten, "Anzahl verwendeter Bytes stimmt nicht überein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_freigeben_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    void* zgr = sp.Anfordern(&sp, sizeof(int));
    g32 verwendet = sp.anfang->verwendet;
    sp.Freigeben(&sp, zgr);

    g32 erwartet = verwendet;
    g32 erhalten = sp.anfang->verwendet;

    TEST_ANNAHME_GL_G32(erwartet, erhalten, "Anzahl verwendeter Bytes stimmt nicht überein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_zurücksetzen_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    return prüfung_ergebnis_erfolg();
}

