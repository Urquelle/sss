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
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher nach Wiederverwendung genullt"), speicher_prüfer_wiederverwendung_genullt_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher feste Größe & Überlauf-Schutz"), speicher_prüfer_feste_größe_und_überlauf_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher Generation, Statistik & Scratch"), speicher_prüfer_generation_und_statistik_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher Datei-Einlesen ohne OS-Leak"), speicher_prüfer_datei_einlesen_ohne_leak_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher Abbild & Zurückspielen"), speicher_prüfer_abbild_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher Ausschnitt & Zurückspielen"), speicher_prüfer_ausschnitt_prüfen, ausgabe);
    speicher_prüfer_prüfung_ausführen(speicher, prüfer, bis_text("Speicher ASan-Poisoning Verifikation"), speicher_prüfer_asan_poisoning_aktiv_prüfen, ausgabe);
}

Prüfung_Ergebnis
speicher_prüfer_initialisierung_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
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
    (void)speicher;
    (void)prüfer;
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
    (void)speicher;
    (void)prüfer;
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
    (void)speicher;
    (void)prüfer;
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

static w32
speicher_prüfer_ist_genullt(const n8* daten, g64 größe)
{
    for (g64 i = 0; i < größe; ++i)
    {
        if (daten[i] != 0)
        {
            return false;
        }
    }
    return true;
}

// Die Arena nullt nur schon benutzten Speicher; beschriebener darf nie durchscheinen
Prüfung_Ergebnis
speicher_prüfer_wiederverwendung_genullt_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena_mit_größe(BIS_SPEICHER_MERKMAL_0, KB(1));

    n8* a = sp.Anfordern(&sp, 100);
    TEST_ANNAHME(speicher_prüfer_ist_genullt(a, 100), "Frischer Speicher muss null sein");
    memset(a, 0xAB, 100);

    // Über die Marke zurück: die neue Anforderung reicht vom benutzten in den frischen Teil
    BIS_speicher_marke_t marke = bis_speicher_marke(&sp);
    n8* b = sp.Anfordern(&sp, 200);
    memset(b, 0xCD, 200);
    TEST_ANNAHME(bis_speicher_bis_marke_zurücksetzen(&sp, marke), "Zurücksetzen auf Marke fehlgeschlagen");
    n8* c = sp.Anfordern(&sp, 500);
    TEST_ANNAHME_GL_ZGR(b, c, "Speicher muss nach der Marke wiederverwendet werden");
    TEST_ANNAHME(speicher_prüfer_ist_genullt(c, 500), "Speicher nach Marke muss null sein");
    memset(c, 0xEF, 500);

    // Zweimal kürzer wiederverwenden: der alte Rest dahinter bleibt als benutzt bekannt
    for (g32 runde = 0; runde < 2; ++runde)
    {
        sp.Zurücksetzen(&sp);
        n8* d = sp.Anfordern(&sp, 16);
        TEST_ANNAHME(speicher_prüfer_ist_genullt(d, 16), "Speicher nach Zurücksetzen muss null sein");
        memset(d, 0x11, 16);
    }
    n8* e = sp.Anfordern(&sp, 700);
    TEST_ANNAHME(speicher_prüfer_ist_genullt(e, 700), "Rest nach kurzem Wiederverwenden muss null sein");

    // Ein Folgeblock, der nach dem Zurücksetzen erneut an die Reihe kommt
    n8* f = sp.Anfordern(&sp, 1500);
    memset(f, 0x77, 1500);
    sp.Zurücksetzen(&sp);
    n8* g = sp.Anfordern(&sp, 1500);
    TEST_ANNAHME_GL_ZGR(f, g, "Folgeblock muss wiederverwendet werden");
    TEST_ANNAHME(speicher_prüfer_ist_genullt(g, 1500), "Wiederverwendeter Folgeblock muss null sein");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_feste_größe_und_überlauf_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena_mit_größe(BIS_SPEICHER_MERKMAL_FESTE_GRÖẞE, KB(4));
    TEST_ANNAHME_IST_NICHT_NULL(sp.anfang, "Feste Arena konnte nicht angelegt werden");

    void* ok1 = sp.Anfordern(&sp, KB(2));
    void* ok2 = sp.Anfordern(&sp, KB(2));
    void* voll = sp.Anfordern(&sp, 16);

    TEST_ANNAHME_IST_NICHT_NULL(ok1, "Erste 2KB Allokation fehlgeschlagen");
    TEST_ANNAHME_IST_NICHT_NULL(ok2, "Zweite 2KB Allokation fehlgeschlagen");
    TEST_ANNAHME_IST_NULL(voll, "Feste Arena darf über Limit hinaus nicht wachsen");
    TEST_ANNAHME_GL_G32(1, (g32)sp.anzahl_blöcke, "Feste Arena darf nur 1 Block haben");

    // Ueberlauf- & Negativ-Schutz
    TEST_ANNAHME_IST_NULL(sp.Anfordern(&sp, -100), "Negative Größe muss NULL liefern");
    TEST_ANNAHME_IST_NULL(sp.Anfordern(&sp, INT64_MAX), "INT64_MAX muss ohne Overflow NULL liefern");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_generation_und_statistik_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(4));

    sp.Anfordern(&sp, KB(2));
    BIS_speicher_marke_t alte_marke = bis_speicher_marke(&sp);

    // Wachstum ueber Blockgrenze hinweg
    sp.Anfordern(&sp, KB(6));
    BIS_speicher_statistik_t st1 = bis_speicher_statistik(&sp);
    TEST_ANNAHME(st1.anzahl_blöcke >= 2, "Arena muss über 4KB gewachsen sein");
    TEST_ANNAHME(st1.spitze_verwendet >= KB(8), "Spitzenverbrauch muss >= 8KB sein");
    TEST_ANNAHME_GL_G32(2, (g32)st1.anzahl_allokationen, "Allokationszähler falsch");

    // Rollback ueber Blockgrenze
    TEST_ANNAHME_GL_G32(1, bis_speicher_bis_marke_zurücksetzen(&sp, alte_marke), "Gültige Marke muss Rollback ausführen");
    BIS_speicher_statistik_t st2 = bis_speicher_statistik(&sp);
    TEST_ANNAHME_GL_G32((g32)KB(2), (g32)st2.aktuell_verwendet, "Verwendet muss nach Rollback auf 2KB stehen");
    TEST_ANNAHME(st2.spitze_verwendet >= KB(8), "Spitzenverbrauch darf durch Rollback nicht sinken");

    // Volles Zuruecksetzen erhoeht Generation -> alte Marke muss abgewiesen werden!
    sp.Zurücksetzen(&sp);
    BIS_speicher_statistik_t st3 = bis_speicher_statistik(&sp);
    TEST_ANNAHME_GL_G32(2, (g32)st3.generation, "Generation muss nach Reset 2 sein");
    TEST_ANNAHME_GL_G32(1, (g32)st3.anzahl_zurücksetzungen, "Reset-Zähler muss 1 sein");
    TEST_ANNAHME_GL_G32(0, bis_speicher_bis_marke_zurücksetzen(&sp, alte_marke),
        "Veraltete Marke aus früherer Generation muss abgewiesen werden");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

static g32 qs_mock_bs_freigegeben = 0;
static BIS_betriebssystem_t qs_echtes_bs = {0};

static void
qs_mock_bs_freigeben(void* zgr)
{
    qs_mock_bs_freigegeben += 1;
    qs_echtes_bs.Freigeben(zgr);
}

static w32
qs_mock_bs_datei_lesen(BIS_text_t dateiname, BIS_datei_t* erg)
{
    const char* inhalt = "Ausführen || () -> G32 { ergo 42. }\n";
    g64 len = (g64)strlen(inhalt);
    char* buf = (char*)qs_echtes_bs.Anfordern(len + 1);
    memcpy(buf, inhalt, (size_t)len + 1);

    erg->name = dateiname;
    erg->größe = len;
    erg->inhalt.daten = buf;
    erg->inhalt.größe = len;
    erg->inhalt.länge = len;
    erg->ist_besitzer = true;
    return true;
}

Prüfung_Ergebnis
speicher_prüfer_datei_einlesen_ohne_leak_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    qs_echtes_bs = bis_bs();
    qs_mock_bs_freigegeben = 0;

    BIS_betriebssystem_t mock_bs = qs_echtes_bs;
    mock_bs.Freigeben = qs_mock_bs_freigeben;
    mock_bs.DateiEinlesen = qs_mock_bs_datei_lesen;

    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(16));
    BIS_datei_t datei = {0};

    TEST_ANNAHME_GL_G32(1, bis_speicher_datei_einlesen(&sp, &mock_bs, bis_text("test.sss"), &datei),
        "bis_speicher_datei_einlesen fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, qs_mock_bs_freigegeben, "OS-Rohpuffer muss sofort nach Arena-Kopie freigegeben werden (0 Leaks)");
    TEST_ANNAHME_GL_G32(0, datei.ist_besitzer, "Besitz muss in der Arena liegen");
    TEST_ANNAHME(bis_text_ist_gleich(datei.inhalt, bis_text("Ausführen || () -> G32 { ergo 42. }\n")),
        "Dateiinhalt in der Arena stimmt nicht");

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_abbild_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(4));
    // Über mehrere Blöcke, mit krummen Größen
    g8* stücke[40];
    for (g32 i = 0; i < 40; ++i)
    {
        stücke[i] = (g8*)sp.Anfordern(&sp, 700 + i);
        memset(stücke[i], i + 1, (size_t)(700 + i));
    }
    BIS_speicher_abbild_t abbild;
    TEST_ANNAHME(bis_speicher_abbild_erstellen(&sp, &abbild), "Abbild erstellen");
    n32 blöcke = sp.anzahl_blöcke;
    for (g32 runde = 0; runde < 3; ++runde)
    {
        g8* danach = NULL;
        for (g32 i = 0; i < 40; ++i)
        {
            memset(stücke[i], 99, (size_t)(700 + i));
            danach = (g8*)sp.Anfordern(&sp, 900);
            TEST_ANNAHME(danach[0] == 0 && danach[899] == 0, "Neuer Speicher muss genullt sein");
            memset(danach, 77, 900);
        }
        TEST_ANNAHME(bis_speicher_abbild_zurückspielen(&sp, &abbild), "Zurückspielen");
        for (g32 i = 0; i < 40; ++i)
        {
            TEST_ANNAHME(stücke[i][0] == i + 1 && stücke[i][699 + i] == i + 1, "Der alte Inhalt muss wieder da sein");
        }
    }
    TEST_ANNAHME(sp.anzahl_blöcke > blöcke && sp.anzahl_blöcke < blöcke * 3, "Blöcke müssen wiederverwendet werden");
    sp.Zurücksetzen(&sp);
    TEST_ANNAHME(!bis_speicher_abbild_zurückspielen(&sp, &abbild), "Nach dem Zurücksetzen gilt das Abbild nicht mehr");
    bis_speicher_abbild_freigeben(&sp, &abbild);
    TEST_ANNAHME(abbild.daten == NULL, "Abbild freigeben");
    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_ausschnitt_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(4));
    g8* davor = sp.Anfordern(&sp, 1000);
    memset(davor, 1, 1000);
    BIS_speicher_marke_t anfang = bis_speicher_marke(&sp);
    // Über mehrere Blöcke, mit krummen Größen und einem Stück über der Grenze für eine Kopie
    enum { ANZAHL = 40, GROẞ = 300000 };
    g8* stücke[ANZAHL];
    for (g32 i = 0; i < ANZAHL; ++i)
    {
        stücke[i] = sp.Anfordern(&sp, 700 + i);
        memset(stücke[i], i + 1, (size_t)(700 + i));
    }
    g8* groß = sp.Anfordern(&sp, GROẞ);
    memset(groß, 55, GROẞ);
    BIS_speicher_ausschnitt_t ausschnitt;
    g64 größe = bis_speicher_größe_seit(&sp, anfang);
    TEST_ANNAHME(bis_speicher_ausschnitt_merken(&sp, anfang, &ausschnitt), "Ausschnitt merken");
    TEST_ANNAHME(ausschnitt.größe == größe && größe >= GROẞ + ANZAHL * 700, "Größe des Ausschnitts");
    for (g32 runde = 0; runde < 3; ++runde)
    {
        memset(davor, 90 + runde, 1000);
        memset(groß, 99, GROẞ);
        for (g32 i = 0; i < ANZAHL; ++i)
        {
            memset(stücke[i], 99, (size_t)(700 + i));
        }
        g8* danach = sp.Anfordern(&sp, 900);
        memset(danach, 77, 900);
        TEST_ANNAHME(bis_speicher_ausschnitt_zurückspielen(&sp, &ausschnitt), "Zurückspielen");
        for (g32 i = 0; i < ANZAHL; ++i)
        {
            TEST_ANNAHME(stücke[i][0] == i + 1 && stücke[i][699 + i] == i + 1, "Der alte Inhalt muss wieder da sein");
        }
        TEST_ANNAHME(groß[0] == 55 && groß[GROẞ / 2] == 55 && groß[GROẞ - 1] == 55, "Auch der eines großen Stücks");
        TEST_ANNAHME(davor[0] == 90 + runde && davor[999] == 90 + runde, "Davor bleibt alles");
        TEST_ANNAHME(danach[0] == 77 && danach[899] == 77, "Danach auch");
    }
    sp.Zurücksetzen(&sp);
    TEST_ANNAHME(!bis_speicher_ausschnitt_zurückspielen(&sp, &ausschnitt), "Nach dem Zurücksetzen gilt er nicht mehr");
    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
speicher_prüfer_asan_poisoning_aktiv_prüfen(BIS_speicher_t* speicher, Speicher_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_scratch_erstellen(KB(4));

    BIS_speicher_marke_t marke = bis_speicher_marke(&sp);
    g8* p = (g8*)sp.Anfordern(&sp, 5);
    TEST_ANNAHME_IST_NICHT_NULL(p, "Allokation fehlgeschlagen");
    p[0] = 11;
    p[4] = 22;

#if defined(BIS_HAT_ASAN)
    TEST_ANNAHME_GL_G32(0, __asan_address_is_poisoned(p + 0), "Nutzbereich [0] darf nicht vergiftet sein");
    TEST_ANNAHME_GL_G32(0, __asan_address_is_poisoned(p + 4), "Nutzbereich [4] darf nicht vergiftet sein");
    TEST_ANNAHME_GL_G32(1, __asan_address_is_poisoned(p + 5), "Alignment-Padding [5] muss unter ASan vergiftet sein");
#endif

    TEST_ANNAHME_GL_G32(1, bis_speicher_bis_marke_zurücksetzen(&sp, marke), "Rollback fehlgeschlagen");

#if defined(BIS_HAT_ASAN)
    TEST_ANNAHME_GL_G32(1, __asan_address_is_poisoned(p + 0), "Zurückgerollter Bereich muss sofort vergiftet sein");
#endif

    g8* p2 = (g8*)sp.Anfordern(&sp, 8);
    TEST_ANNAHME_GL_ZGR(p, p2, "Neuallokation muss zurückgerollten Speicher recyceln");
    TEST_ANNAHME_GL_G32(0, p2[0], "Recycelter Speicher muss genullt sein");

#if defined(BIS_HAT_ASAN)
    TEST_ANNAHME_GL_G32(0, __asan_address_is_poisoned(p2 + 7), "Neu allokierter Bereich muss entgiftet sein");
#endif

    bis_speicher_scratch_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

