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
    QS_AUSGABE(prüfung(speicher, prüfer));
}

void
speicher_prüfer_alle_prüfungen_ausführen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer, FILE* ausgabe)
{
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicherinitialisierung"), speicher_prüfer_initialisierung_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher anfordern"), speicher_prüfer_anfordern_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher freigeben"), speicher_prüfer_freigeben_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher zurücksetzen"), speicher_prüfer_zurücksetzen_prüfen, ausgabe);
}

Prüfung_Ergebnis
speicher_prüfer_initialisierung_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    TEST_ANNAHME_IST_NICHT_NULL(sp.ende, "Speicherblock darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(sp.anfang, "Speicherblock darf nicht NULL sein");
    TEST_ANNAHME_GL_ZGR(sp.anfang, sp.ende, "Zeiger müssen gleich sein");

    TEST_ANNAHME_IST_NICHT_NULL(sp.Anfordern, "Anfordern darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(sp.Freigeben, "Freigeben darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(sp.Zurücksetzen, "Zurücksetzen darf nicht NULL sein");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_anfordern_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    g64 verwendet_vorher = sp.anfang->verwendet;
    sp.Anfordern(&sp, sizeof(int));
    g64 verwendet_nachher = sp.anfang->verwendet;

    g64 erwartet = bis_speicher_größe_ausgerichtet(sizeof(int));
    g64 erhalten = verwendet_nachher - verwendet_vorher;

    TEST_ANNAHME_GL_G32(erwartet, erhalten, "Anzahl verwendeter Bytes stimmt nicht überein");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_freigeben_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    void* zgr = sp.Anfordern(&sp, sizeof(int));
    g64 verwendet = sp.anfang->verwendet;
    sp.Freigeben(&sp, zgr);

    TEST_ANNAHME_GL_G32(verwendet, sp.anfang->verwendet, "Anzahl verwendeter Bytes stimmt nicht überein");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_zurücksetzen_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    void* p1 = sp.Anfordern(&sp, 64);
    TEST_ANNAHME_IST_NICHT_NULL(p1, "Allokation fehlgeschlagen");
    TEST_ANNAHME_UNGL_G32(0, sp.anfang->verwendet, "Verwendet muss nach Allokation > 0 sein");

    sp.Zurücksetzen(&sp);
    TEST_ANNAHME_GL_G32(0, sp.anfang->verwendet, "Verwendet muss nach Zurücksetzen 0 sein");
    TEST_ANNAHME_GL_ZGR(sp.anfang, sp.ende, "Ende muss nach Zurücksetzen wieder auf Anfang zeigen");

    void* p2 = sp.Anfordern(&sp, 64);
    TEST_ANNAHME_GL_ZGR(p1, p2, "Speicherblock muss nach Zurücksetzen wiederverwendet werden");

    bis_speicher_arena_zerstören(&sp);
    TEST_ANNAHME_IST_NULL(sp.anfang, "Anfang muss nach Zerstören NULL sein");
    TEST_ANNAHME_GL_G32(0, sp.anzahl_blöcke, "Blockanzahl muss nach Zerstören 0 sein");

    return prüfung_ergebnis_erfolg();
}

