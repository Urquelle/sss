#include "bs_prüfungen.h"

#include <stdint.h>
#include <string.h>

BS_Prüfer
bs_prüfer(void)
{
    BS_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

void
bs_prüfer_prüfung_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer,
    BIS_text_t name,
    BS_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(speicher, bs, prüfer));
}

void
bs_prüfer_alle_prüfungen_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer,
    FILE* ausgabe)
{
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS Speicher Anfordern & Freigeben"), bs_prüfer_speicher_anfordern_und_freigeben_prüfen, ausgabe);
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS Datei Schreiben, Lesen, Existenz & Freigeben (UTF-8)"), bs_prüfer_datei_schreiben_lesen_und_freigeben_prüfen, ausgabe);
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS Pfad-Normalisierung, Auflösung & Arbeitsverzeichnis"), bs_prüfer_pfad_normalisierung_und_auflösung_prüfen, ausgabe);
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS Konsole Kapselung"), bs_prüfer_konsole_kapselung_prüfen, ausgabe);
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS Hochauflösende Zeitmessung"), bs_prüfer_zeitmessung_prüfen, ausgabe);
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS ProzessAusführen & Ausgabe-Erfassung"), bs_prüfer_prozess_ausführen_prüfen, ausgabe);
    bs_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("BS Umlaute in Kommandozeilen-Argumenten (sss --check)"), bs_prüfer_umlaute_in_kommandozeile_prüfen, ausgabe);
}

Prüfung_Ergebnis
bs_prüfer_speicher_anfordern_und_freigeben_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    TEST_ANNAHME_IST_NICHT_NULL(bs->Anfordern, "bs.Anfordern darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->Freigeben, "bs.Freigeben darf nicht NULL sein");

    TEST_ANNAHME_IST_NULL(bs->Anfordern(0), "Anfordern(0) muss NULL liefern");
    TEST_ANNAHME_IST_NULL(bs->Anfordern(-16), "Anfordern(-16) muss NULL liefern");

    g8* block = (g8*)bs->Anfordern(4096);
    TEST_ANNAHME_IST_NICHT_NULL(block, "Anfordern(4096) fehlgeschlagen");
    TEST_ANNAHME(((uintptr_t)block % 16) == 0, "OS-Speicher muss 16-Byte-ausgerichtet sein");

    for (g32 i = 0; i < 64; ++i)
    {
        TEST_ANNAHME_GL_G32(0, block[i], "OS-Speicher muss initial genullt sein");
    }

    block[0] = 42;
    block[4095] = 99;
    TEST_ANNAHME_GL_G32(42, block[0], "Schreiben/Lesen am Blockanfang fehlgeschlagen");
    TEST_ANNAHME_GL_G32(99, block[4095], "Schreiben/Lesen am Blockende fehlgeschlagen");

    bs->Freigeben(block);
    bs->Freigeben(NULL); // Darf nicht abstuerzen

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bs_prüfer_datei_schreiben_lesen_und_freigeben_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    TEST_ANNAHME_IST_NICHT_NULL(bs->DateiEinlesen, "bs.DateiEinlesen darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->DateiSchreiben, "bs.DateiSchreiben darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->DateiExistiert, "bs.DateiExistiert darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->DateiLöschen, "bs.DateiLöschen darf nicht NULL sein");

    BIS_text_t pfad = bis_text("e/qs_bs_prüf_datei_äöüß.txt");
    BIS_text_t inhalt = bis_text("Hallo SSS-Welt! Umlaute: äöüÄÖÜß, Emoji: 🚀\nZeile 2.\n");

    // Sicherstellen, dass Altdatei ggf. entfernt ist
    if (bis_bs_datei_existiert(bs, pfad))
    {
        bis_bs_datei_löschen(bs, pfad);
    }
    TEST_ANNAHME(!bis_bs_datei_existiert(bs, pfad), "Datei darf vor dem Schreiben nicht existieren");

    // Schreiben & Existenz pruefen
    TEST_ANNAHME(bis_bs_datei_schreiben(bs, pfad, inhalt), "bis_bs_datei_schreiben fehlgeschlagen");
    TEST_ANNAHME(bis_bs_datei_existiert(bs, pfad), "Geschriebene Datei muss existieren");

    // Direkt ueber OS einlesen und wieder freigeben
    BIS_datei_t roh = {0};
    TEST_ANNAHME(bs->DateiEinlesen(pfad, &roh), "bs.DateiEinlesen fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, roh.ist_besitzer, "Rohdatei muss Besitzer ihres OS-Puffers sein");
    TEST_ANNAHME(bis_text_ist_gleich(roh.inhalt, inhalt), "Eingelesener UTF-8-Inhalt stimmt nicht");

    bis_bs_datei_freigeben(bs, &roh);
    TEST_ANNAHME_IST_NULL(roh.inhalt.daten, "Freigegebene Datei muss NULL-Daten haben");
    TEST_ANNAHME_GL_G32(0, roh.ist_besitzer, "Freigegebene Datei darf kein Besitzer mehr sein");
    bis_bs_datei_freigeben(bs, &roh); // Doppelte Freigabe muss sicher sein
    bis_bs_datei_freigeben(bs, NULL); // NULL muss sicher sein

    // Leere Datei schreiben und einlesen
    BIS_text_t leer = bis_text("");
    TEST_ANNAHME(bis_bs_datei_schreiben(bs, pfad, leer), "Schreiben leerer Datei fehlgeschlagen");
    BIS_datei_t leer_datei = {0};
    TEST_ANNAHME(bs->DateiEinlesen(pfad, &leer_datei), "Einlesen leerer Datei fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, leer_datei.größe, "Leere Datei muss Größe 0 haben");
    bis_bs_datei_freigeben(bs, &leer_datei);

    // Umbenennen ersetzt eine vorhandene Datei
    const char* anderer_pfad = "e/qs_bs_prüf_umbenannt_äöüß.txt";
    TEST_ANNAHME(bis_bs_datei_schreiben(bs, bis_text((char*)anderer_pfad), bis_text("alt")), "Schreiben fehlgeschlagen");
    TEST_ANNAHME(bis_bs_datei_schreiben(bs, pfad, inhalt), "Schreiben fehlgeschlagen");
    TEST_ANNAHME(bis_bs_datei_umbenennen(pfad.daten, anderer_pfad), "Umbenennen fehlgeschlagen");
    TEST_ANNAHME(!bis_bs_datei_existiert(bs, pfad), "Umbenannte Datei darf unter dem alten Namen nicht existieren");
    TEST_ANNAHME(!bis_bs_datei_umbenennen(pfad.daten, anderer_pfad), "Fehlende Datei darf sich nicht umbenennen lassen");
    TEST_ANNAHME(bis_bs_datei_umbenennen(anderer_pfad, pfad.daten), "Zurückbenennen fehlgeschlagen");
    BIS_datei_t umbenannt = {0};
    TEST_ANNAHME(bs->DateiEinlesen(pfad, &umbenannt), "Einlesen der umbenannten Datei fehlgeschlagen");
    TEST_ANNAHME(bis_text_ist_gleich(umbenannt.inhalt, inhalt), "Umbenannte Datei hat den falschen Inhalt");
    bis_bs_datei_freigeben(bs, &umbenannt);

    // Loeschen & danach nicht mehr vorhanden
    TEST_ANNAHME(bis_bs_datei_löschen(bs, pfad), "bis_bs_datei_löschen fehlgeschlagen");
    TEST_ANNAHME(!bis_bs_datei_existiert(bs, pfad), "Gelöschte Datei darf nicht mehr existieren");

    // Ungueltige Eingaben muessen sauber fehlschlagen
    BIS_text_t ungültig_text = { .daten = NULL, .größe = 5, .länge = 0 };
    TEST_ANNAHME(!bis_bs_datei_schreiben(bs, bis_text(""), inhalt), "Leerer Dateiname muss fehlschlagen");
    TEST_ANNAHME(!bis_bs_datei_schreiben(bs, pfad, ungültig_text), "NULL-Inhalt mit Größe > 0 muss fehlschlagen");
    TEST_ANNAHME(!bs->DateiEinlesen(bis_text("e/existiert_garantiert_nicht_xyz.sss"), &roh), "Fehlende Datei muss fehlschlagen");
    TEST_ANNAHME(!bs->DateiEinlesen(pfad, NULL), "NULL-Ergebniszeiger muss fehlschlagen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bs_prüfer_pfad_normalisierung_und_auflösung_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)bs;
    (void)prüfer;
    TEST_ANNAHME(bis_bs_pfad_ist_trenner('/'), "'/' muss als Trenner erkannt werden");
    TEST_ANNAHME(bis_bs_pfad_ist_trenner('\\'), "'\\' muss als Trenner erkannt werden");
    TEST_ANNAHME(!bis_bs_pfad_ist_trenner('a'), "'a' ist kein Trenner");

    TEST_ANNAHME(bis_bs_pfad_ist_absolut(bis_text("/usr/bin")), "POSIX-Pfad muss absolut sein");
    TEST_ANNAHME(bis_bs_pfad_ist_absolut(bis_text("C:\\Entwicklung\\sss")), "Windows-Pfad muss absolut sein");
    TEST_ANNAHME(!bis_bs_pfad_ist_absolut(bis_text("d/mathe.sss")), "Relativer Pfad darf nicht absolut sein");

    TEST_ANNAHME(bis_text_ist_gleich(bis_bs_pfad_verzeichnis(bis_text("a/b/c.sss")), bis_text("a/b/")), "Verzeichnis-Extraktion fehlgeschlagen");
    TEST_ANNAHME(bis_text_ist_gleich(bis_bs_pfad_dateiname(bis_text("a/b/c.sss")), bis_text("c.sss")), "Dateiname-Extraktion fehlgeschlagen");
    TEST_ANNAHME(bis_text_ist_gleich(bis_bs_pfad_dateiname(bis_text("nur_datei.sss")), bis_text("nur_datei.sss")), "Dateiname ohne Verzeichnis fehlgeschlagen");

    char puffer[256];
    g64 länge = 0;

    TEST_ANNAHME(bis_bs_pfad_normalisieren(bis_text("d\\sub\\..\\mathe.sss"), puffer, (g64)sizeof(puffer), &länge), "Normalisierung fehlgeschlagen");
    TEST_ANNAHME_TXTGL("d/mathe.sss", puffer, "Normalisierter Pfad stimmt nicht");
    TEST_ANNAHME_GL_G32(11, länge, "Normalisierte Länge stimmt nicht");

    TEST_ANNAHME(bis_bs_pfad_normalisieren(bis_text("/../../a/./b/../c.sss"), puffer, (g64)sizeof(puffer), NULL), "Wurzel-Normalisierung fehlgeschlagen");
    TEST_ANNAHME_TXTGL("/a/c.sss", puffer, "Wurzel-Normalisierung darf nicht über '/' hinausgehen");

    TEST_ANNAHME(bis_bs_pfad_normalisieren(bis_text("C:\\foo\\bar\\..\\ümlaut.sss"), puffer, (g64)sizeof(puffer), NULL), "Windows-UTF8-Normalisierung fehlgeschlagen");
    TEST_ANNAHME_TXTGL("C:/foo/ümlaut.sss", puffer, "Windows-UTF8-Normalisierung stimmt nicht");

    TEST_ANNAHME(bis_bs_pfad_normalisieren(bis_text("../../a/b/../c"), puffer, (g64)sizeof(puffer), NULL), "Relatives '..' muss erhalten bleiben");
    TEST_ANNAHME_TXTGL("../../a/c", puffer, "Relatives '..' stimmt nicht");

    TEST_ANNAHME(bis_bs_pfad_auflösen(bis_text("projekt/src/haupt.sss"), bis_text("../lib/mathe.sss"), puffer, (g64)sizeof(puffer), NULL), "Relative Pfadauflösung fehlgeschlagen");
    TEST_ANNAHME_TXTGL("projekt/lib/mathe.sss", puffer, "Relative Pfadauflösung stimmt nicht");

    TEST_ANNAHME(bis_bs_pfad_auflösen(bis_text("projekt/src/haupt.sss"), bis_text("/opt/std/ea.sss"), puffer, (g64)sizeof(puffer), NULL), "Absolute Pfadauflösung fehlgeschlagen");
    TEST_ANNAHME_TXTGL("/opt/std/ea.sss", puffer, "Absoluter Zielpfad muss Basis überschreiben");

    // Zu kleiner Zielpuffer
    char winzig[4];
    TEST_ANNAHME(!bis_bs_pfad_normalisieren(bis_text("langer/pfad/datei.sss"), winzig, (g64)sizeof(winzig), NULL), "Zu kleiner Zielpuffer muss fehlschlagen");

    // Arbeitsverzeichnis & UTF-8 vollstaendiger Pfad
    char av[1024];
    TEST_ANNAHME(bis_bs_arbeitsverzeichnis(av, (g64)sizeof(av)), "bis_bs_arbeitsverzeichnis fehlgeschlagen");
    TEST_ANNAHME(strlen(av) > 0, "Arbeitsverzeichnis darf nicht leer sein");
    TEST_ANNAHME(!bis_bs_arbeitsverzeichnis(winzig, 1), "Arbeitsverzeichnis mit Puffergröße 1 muss fehlschlagen");

    char voll[1024];
    TEST_ANNAHME(bis_bs_vollständiger_pfad("d/büro_prüf.sss", voll, (g64)sizeof(voll)), "UTF-8 vollständiger Pfad fehlgeschlagen");
    TEST_ANNAHME(strstr(voll, "büro_prüf.sss") != NULL, "UTF-8 vollständiger Pfad muss Umlaute bewahren");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bs_prüfer_konsole_kapselung_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    TEST_ANNAHME_IST_NICHT_NULL(bs->KonsoleInit, "bs.KonsoleInit darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->KonsoleIstTerminal, "bs.KonsoleIstTerminal darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->KonsoleSchreiben, "bs.KonsoleSchreiben darf nicht NULL sein");
    TEST_ANNAHME_IST_NICHT_NULL(bs->KonsoleZeileLesen, "bs.KonsoleZeileLesen darf nicht NULL sein");

    bis_bs_konsole_init(bs);

    // Terminal-Erkennung muss deterministisch ohne Absturz ausfuehren
    (void)bis_bs_konsole_ist_terminal(bs, BIS_KONSOLE_EINGABE);
    (void)bis_bs_konsole_ist_terminal(bs, BIS_KONSOLE_AUSGABE);
    (void)bis_bs_konsole_ist_terminal(bs, BIS_KONSOLE_FEHLER);
    TEST_ANNAHME(!bis_bs_konsole_ist_terminal(bs, (BIS_konsole_kanal_t)99), "Ungültiger Konsolenkanal muss false liefern");

    // Leeres Schreiben ist gueltig, ungültige Kanäle/Zeiger schlagen fehl
    TEST_ANNAHME(bis_bs_konsole_schreiben(bs, BIS_KONSOLE_AUSGABE, bis_text("")), "Leere Konsolenausgabe muss erfolgreich sein");
    TEST_ANNAHME(bis_bs_konsole_schreiben(bs, BIS_KONSOLE_FEHLER, bis_text("")), "Leere Fehlerausgabe muss erfolgreich sein");
    TEST_ANNAHME(!bis_bs_konsole_schreiben(bs, BIS_KONSOLE_EINGABE, bis_text("x")), "Schreiben auf Eingabekanal muss fehlschlagen");

    BIS_text_t ungültig = { .daten = NULL, .größe = 3, .länge = 0 };
    TEST_ANNAHME(!bis_bs_konsole_schreiben(bs, BIS_KONSOLE_AUSGABE, ungültig), "NULL-Text mit Größe > 0 muss fehlschlagen");

    char klein[2];
    TEST_ANNAHME(!bis_bs_konsole_zeile_lesen(bs, NULL, 16, NULL), "NULL-Puffer beim Zeilenlesen muss fehlschlagen");
    TEST_ANNAHME(!bis_bs_konsole_zeile_lesen(bs, klein, 1, NULL), "Puffergröße 1 beim Zeilenlesen muss fehlschlagen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bs_prüfer_zeitmessung_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    TEST_ANNAHME_IST_NICHT_NULL(bs->ZeitNs, "bs.ZeitNs darf nicht NULL sein");

    n64 t1 = bis_bs_zeit_ns(bs);
    volatile n64 summe = 0;
    for (n64 i = 0; i < 10000; ++i)
    {
        summe += i;
    }
    n64 t2 = bis_bs_zeit_ns(bs);

    TEST_ANNAHME(t1 > 0, "Zeitstempel t1 muss > 0 sein");
    TEST_ANNAHME(t2 >= t1, "Monotone Zeitmessung darf nicht rückwärts laufen");

    // Umrechnungsfunktionen pruefen
    d64 sek = bis_bs_zeit_differenz_s(1000000000ULL, 2500000000ULL);
    d64 ms = bis_bs_zeit_differenz_ms(1000000000ULL, 2500000000ULL);
    d64 us = bis_bs_zeit_differenz_us(1000000000ULL, 2500000000ULL);

    TEST_ANNAHME(sek > 1.499 && sek < 1.501, "bis_bs_zeit_differenz_s muss 1.5s ergeben");
    TEST_ANNAHME(ms > 1499.9 && ms < 1500.1, "bis_bs_zeit_differenz_ms muss 1500.0ms ergeben");
    TEST_ANNAHME(us > 1499999.0 && us < 1500001.0, "bis_bs_zeit_differenz_us muss 1500000.0us ergeben");

    // Rueckwaerts-Schutz
    TEST_ANNAHME(bis_bs_zeit_differenz_s(500, 100) == 0.0, "Negative Zeitspanne muss 0.0s ergeben");
    TEST_ANNAHME(bis_bs_zeit_differenz_ms(500, 100) == 0.0, "Negative Zeitspanne muss 0.0ms ergeben");
    TEST_ANNAHME(bis_bs_zeit_differenz_us(500, 100) == 0.0, "Negative Zeitspanne muss 0.0us ergeben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bs_prüfer_prozess_ausführen_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
    char clang[1024];
    TEST_ANNAHME(bis_bs_programm_suchen("clang", clang, (g64)sizeof(clang)), "clang muss sich über PATH finden lassen");
    TEST_ANNAHME(bis_bs_datei_existiert(bs, bis_text(clang)), "Gefundenes Programm muss existieren");
    TEST_ANNAHME(!bis_bs_programm_suchen("qs-gibt-es-nicht", clang, (g64)sizeof(clang)), "Unbekanntes Programm darf nicht gefunden werden");

    TEST_ANNAHME_IST_NICHT_NULL(bs->ProzessAusführen, "bs.ProzessAusführen darf nicht NULL sein");

    // Ungültige Argumente müssen sauber fehlschlagen
    g32 code = -1;
    TEST_ANNAHME(!bis_bs_prozess_ausführen(bs, NULL, 0, &code, NULL, 0, NULL), "Leere Argumentliste muss fehlschlagen");

    char ausgabe[1024];
    g64 länge = 0;
#if defined(_WIN32) || defined(WIN32)
    const char* args[] = { "cmd.exe", "/c", "echo SSS_PROZESS_OK" };
    w32 ok = bis_bs_prozess_ausführen(bs, args, 3, &code, ausgabe, (g64)sizeof(ausgabe), &länge);
#else
    const char* args[] = { "echo", "SSS_PROZESS_OK" };
    w32 ok = bis_bs_prozess_ausführen(bs, args, 2, &code, ausgabe, (g64)sizeof(ausgabe), &länge);
#endif
    TEST_ANNAHME(ok, "bis_bs_prozess_ausführen fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, code, "Kindprozess muss Exit-Code 0 liefern");
    TEST_ANNAHME(länge > 0, "Erfasste Prozessausgabe darf nicht leer sein");
    TEST_ANNAHME(strstr(ausgabe, "SSS_PROZESS_OK") != NULL, "Prozessausgabe muss SSS_PROZESS_OK enthalten");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bs_prüfer_umlaute_in_kommandozeile_prüfen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    BS_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;
#if defined(_WIN32) || defined(WIN32)
    const char* ersteller = "e/sss.exe";
#else
    const char* ersteller = "e/sss";
#endif
    const char* quelldatei = "e/qs_später_ß.sss";
    TEST_ANNAHME(
        bis_bs_datei_schreiben(bs, bis_text((char*)quelldatei), bis_text("Ausführen || () { }\n")),
        "Prüfdatei konnte nicht geschrieben werden");

    const char* args[] = { ersteller, "--check", quelldatei };
    char ausgabe[2048] = {0};
    g32 code = -1;
    g64 länge = 0;
    w32 ok = bis_bs_prozess_ausführen(bs, args, 3, &code, ausgabe, (g64)sizeof(ausgabe), &länge);
    bis_bs_datei_löschen(bs, bis_text((char*)quelldatei));

    TEST_ANNAHME(ok, "Ersteller konnte nicht gestartet werden");
    TEST_ANNAHME_GL_G32(0, code, "Quelldatei mit Umlaut im Namen muss gelesen werden");

    return prüfung_ergebnis_erfolg();
}
