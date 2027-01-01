#include "tabelle_prüfungen.h"

#include <string.h>

Tabelle_Prüfer
tabelle_prüfer(void)
{
    Tabelle_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

void
tabelle_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer, BIS_text_t name, Tabelle_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
tabelle_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer, FILE* ausgabe)
{
    tabelle_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("HashMap Grundlagen und UTF-8"), tabelle_prüfer_hashmap_grundlagen_prüfen, ausgabe);
    tabelle_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("HashMap Rehash ueber 500 Eintraege"), tabelle_prüfer_hashmap_rehash_prüfen, ausgabe);
    tabelle_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("String Interning Zeiger-Gleichheit"), tabelle_prüfer_interning_prüfen, ausgabe);
    tabelle_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Arena Speicher-Checkpoints"), tabelle_prüfer_speicher_marke_prüfen, ausgabe);
    tabelle_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Quelle Zeilenindex UTF-8 und UTF-16"), tabelle_prüfer_quelle_zeilenindex_prüfen, ausgabe);
    tabelle_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Rich Diagnostics Format und Sortierung"), tabelle_prüfer_diagnostik_format_und_sortierung_prüfen, ausgabe);
}

Prüfung_Ergebnis
tabelle_prüfer_hashmap_grundlagen_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_tabelle_t* tab = bis_tabelle_erstellen(schöpfer->pspeicher);
    bis_tabelle_init(schöpfer->pspeicher, tab, 16);

    g32 w1 = 10, w2 = 20, w3 = 30, w4 = 40;
    bis_tabelle_setzen(schöpfer->pspeicher, tab, bis_text("ä"), &w1);
    bis_tabelle_setzen(schöpfer->pspeicher, tab, bis_text("ö"), &w2);
    bis_tabelle_setzen(schöpfer->pspeicher, tab, bis_text("ü"), &w3);
    bis_tabelle_setzen(schöpfer->pspeicher, tab, bis_text("😈"), &w4);

    TEST_ANNAHME_GL_G32(4, tab->anzahl, "Falsche Tabellenanzahl");
    TEST_ANNAHME_GL_G32(10, *(g32*)bis_tabelle_suchen(tab, bis_text("ä")), "Falscher Wert fuer ä");
    TEST_ANNAHME_GL_G32(20, *(g32*)bis_tabelle_suchen(tab, bis_text("ö")), "Falscher Wert fuer ö");
    TEST_ANNAHME_GL_G32(30, *(g32*)bis_tabelle_suchen(tab, bis_text("ü")), "Falscher Wert fuer ü");
    TEST_ANNAHME_GL_G32(40, *(g32*)bis_tabelle_suchen(tab, bis_text("😈")), "Falscher Wert fuer Emoji");
    TEST_ANNAHME_IST_NULL(bis_tabelle_suchen(tab, bis_text("fehlt")), "Nicht vorhandener Schluessel muss NULL liefern");

    g32 w1_neu = 99;
    bis_tabelle_setzen(schöpfer->pspeicher, tab, bis_text("ä"), &w1_neu);
    TEST_ANNAHME_GL_G32(4, tab->anzahl, "Ueberschreiben darf Anzahl nicht erhoehen");
    TEST_ANNAHME_GL_G32(99, *(g32*)bis_tabelle_suchen(tab, bis_text("ä")), "Ueberschriebener Wert falsch");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
tabelle_prüfer_hashmap_rehash_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_tabelle_t* tab = bis_tabelle_erstellen(schöpfer->pspeicher);
    bis_tabelle_init(schöpfer->pspeicher, tab, 16);

    g32 anzahl = 550;
    g32* werte = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, (g64)anzahl * (g64)sizeof(g32));

    for (g32 i = 0; i < anzahl; ++i)
    {
        werte[i] = i * 7;
        char* schlüssel_daten = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 32);
        snprintf(schlüssel_daten, 32, "schlüssel_%d", i);
        bis_tabelle_setzen(schöpfer->pspeicher, tab, bis_text(schlüssel_daten), &werte[i]);
    }

    TEST_ANNAHME_GL_G32(anzahl, tab->anzahl, "Falsche Anzahl nach Rehash");

    for (g32 i = 0; i < anzahl; ++i)
    {
        char puffer[32];
        snprintf(puffer, sizeof(puffer), "schlüssel_%d", i);
        g32* gefunden = (g32*)bis_tabelle_suchen(tab, bis_text(puffer));
        TEST_ANNAHME_IST_NICHT_NULL(gefunden, "Schluessel nach Rehash nicht gefunden");
        TEST_ANNAHME_GL_G32(i * 7, *gefunden, "Falscher Wert nach Rehash");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
tabelle_prüfer_interning_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_intern_t* intern = bis_intern_erstellen(schöpfer->pspeicher);
    bis_intern_init(schöpfer->pspeicher, intern, 32);

    char buf1[] = "größe";
    char buf2[] = "größe";
    char buf3[] = "größx";

    BIS_text_t t1 = bis_intern_cstr(schöpfer->pspeicher, intern, buf1);
    BIS_text_t t2 = bis_intern_cstr(schöpfer->pspeicher, intern, buf2);
    BIS_text_t t3 = bis_intern_cstr(schöpfer->pspeicher, intern, buf3);

    TEST_ANNAHME_GL_ZGR(t1.daten, t2.daten, "Internierte identische Strings muessen denselben Zeiger haben");
    TEST_ANNAHME(t1.daten != t3.daten, "Unterschiedliche Strings duerfen nicht denselben Zeiger haben");
    TEST_ANNAHME_TXTGL("größe", t1.daten, "Internierter Text stimmt nicht");
    TEST_ANNAHME_GL_G32(5, (g32)t1.länge, "Codepoint-Laenge des internierten Texts falsch");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
tabelle_prüfer_speicher_marke_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    void* basis = sp.Anfordern(&sp, 64);
    TEST_ANNAHME_IST_NICHT_NULL(basis, "Basis-Allokation fehlgeschlagen");

    BIS_speicher_marke_t marke = bis_speicher_marke(&sp);
    void* temp1 = sp.Anfordern(&sp, 256);
    TEST_ANNAHME_IST_NICHT_NULL(temp1, "Temp-Allokation fehlgeschlagen");
    TEST_ANNAHME(sp.ende->verwendet > marke.verwendet, "Verwendet muss nach Allokation groesser sein");

    bis_speicher_bis_marke_zurücksetzen(&sp, marke);
    TEST_ANNAHME_GL_G32(marke.verwendet, sp.ende->verwendet, "Marke wurde nicht exakt wiederhergestellt");

    void* temp2 = sp.Anfordern(&sp, 256);
    TEST_ANNAHME_GL_ZGR(temp1, temp2, "Speicher ab Marke muss wiederverwendet werden");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
tabelle_prüfer_quelle_zeilenindex_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_text_t inhalt = bis_text("erste zeile\n😈 x = 1.\ndritte");
    SPF_quelle_t* q = spf_quelle_erstellen(schöpfer->pspeicher);
    spf_quelle_init(schöpfer->pspeicher, q, 1, bis_text("probe.sss"), inhalt);

    TEST_ANNAHME_GL_G32(3, q->anzahl_zeilen, "Falsche Zeilenanzahl");

    // Zeile 2 beginnt nach "erste zeile\n" (12 Bytes); "😈 " = 4 + 1 = 5 Bytes -> 'x' bei Offset 17
    SPF_quelle_position_t pos = spf_quelle_position(q, 17);
    TEST_ANNAHME_GL_G32(2, pos.zeile, "Falsche Zeilennummer");
    TEST_ANNAHME_GL_G32(3, pos.spalte_utf8, "Falsche UTF-8 Spalte nach Emoji");
    TEST_ANNAHME_GL_G32(4, pos.spalte_utf16, "Falsche UTF-16 Spalte nach Emoji (Surrogate-Paar)");

    BIS_text_t zeile2 = spf_quelle_zeile(q, 2);
    TEST_ANNAHME(bis_text_ist_gleich(bis_text("😈 x = 1."), zeile2), "Zeileninhalt falsch");
    TEST_ANNAHME_GL_G32(11, (g32)zeile2.größe, "Byte-Groesse der Zeile 2 falsch");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
tabelle_prüfer_diagnostik_format_und_sortierung_prüfen(SPF_schöpfer_t* schöpfer, Tabelle_Prüfer* prüfer)
{
    (void)prüfer;
    SPF_diagnostik_t* diag = spf_diagnostik(schöpfer->pspeicher);
    BIS_text_t src = bis_text("a = foo.\nb = bar.");

    const SPF_quelle_t* q_z = spf_quelle(schöpfer->pspeicher, bis_text("z.sss"), src);
    const SPF_quelle_t* q_a = spf_quelle(schöpfer->pspeicher, bis_text("a.sss"), src);
    SPF_zeichen_t z_b = spf_zeichen_mit_daten((BIS_text_t){ .daten = src.daten + 13, .größe = 1, .länge = 1 }, 13, 1, q_z);
    SPF_zeichen_t z_b_end = spf_zeichen_mit_daten((BIS_text_t){ .daten = src.daten + 16, .größe = 1, .länge = 1 }, 16, 1, q_z);
    SPF_zeichen_t z_a = spf_zeichen_mit_daten((BIS_text_t){ .daten = src.daten + 4, .größe = 1, .länge = 1 }, 4, 1, q_a);
    SPF_zeichen_t z_a_end = spf_zeichen_mit_daten((BIS_text_t){ .daten = src.daten + 7, .größe = 1, .länge = 1 }, 7, 1, q_a);

    spf_diagnostik_melden_fehler_unbekannter_bezeichner(schöpfer->pspeicher, diag, spf_spanne_zeichen(z_b, z_b_end), bis_text("bar"));
    spf_diagnostik_melden_fehler_unbekannter_bezeichner(schöpfer->pspeicher, diag, spf_spanne_zeichen(z_a, z_a_end), bis_text("foo"));

    spf_diagnostik_sortieren(diag);

    SPF_meldung_t* m0 = (SPF_meldung_t*)bis_feld_zgr_element(diag->meldungen, 0);
    SPF_meldung_t* m1 = (SPF_meldung_t*)bis_feld_zgr_element(diag->meldungen, 1);

    TEST_ANNAHME_TXTGL("a.sss", spf_stelle_datei(&m0->spanne.von).daten, "Sortierung nach Datei fehlgeschlagen");
    TEST_ANNAHME_TXTGL("z.sss", spf_stelle_datei(&m1->spanne.von).daten, "Sortierung nach Datei fehlgeschlagen");
    TEST_ANNAHME(strstr(m0->fehler->text.daten, "foo") != NULL, "Formatierte Diagnose muss konkreten Bezeichner 'foo' enthalten");
    TEST_ANNAHME(strstr(m1->fehler->text.daten, "bar") != NULL, "Formatierte Diagnose muss konkreten Bezeichner 'bar' enthalten");

    char vollpfad[1024];
    TEST_ANNAHME(bis_bs_vollständiger_pfad("a.sss", vollpfad, (g64)sizeof(vollpfad)), "Vollständiger Pfad für relative Datei muss auflösbar sein");
    TEST_ANNAHME(strstr(vollpfad, "a.sss") != NULL, "Aufgelöster Pfad muss Dateinamen enthalten");

    char klein[2];
    TEST_ANNAHME(!bis_bs_vollständiger_pfad("a.sss", klein, (g64)sizeof(klein)), "Zu kleiner Zielpuffer muss fehlschlagen");
    TEST_ANNAHME(!bis_bs_vollständiger_pfad(NULL, vollpfad, (g64)sizeof(vollpfad)), "NULL-Dateiname muss fehlschlagen");
    TEST_ANNAHME(!bis_bs_vollständiger_pfad("", vollpfad, (g64)sizeof(vollpfad)), "Leerer Dateiname muss fehlschlagen");

    return prüfung_ergebnis_erfolg();
}
