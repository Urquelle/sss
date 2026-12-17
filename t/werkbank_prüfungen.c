// Prüfungen für Werkbänke (sss-5cq, k/workbench.md). Sie rufen den gebauten Ersteller e/sss auf.
#include "werkbank_prüfungen.h"

#include <stdio.h>
#include <string.h>

#if defined(_WIN32) || defined(WIN32)
#define QS_WB_ERSTELLER "e/sss.exe"
#define QS_WB_PROGRAMM  "e/qs_wb_programm.exe"
#else
#define QS_WB_ERSTELLER "e/sss"
#define QS_WB_PROGRAMM  "e/qs_wb_programm"
#endif

#define QS_WB_AUSGABE_GRÖSSE 16384

static const char qs_wb_ziel[] =
    "Ausführen || () -> G32 { #ausgabe »aus dem Ziel« ergo 7. }\n";

// Zustand, Abonnent und Werkbank; die Fälle setzen die Rümpfe ein
#define QS_WB_KOPF                                                                                   \
    "#lade \"std/ersteller.sss\"\n"                                                                   \
    "Z || schablone { n | G32. art | G32. bank | Werkbank. }\n"                                     \
    "B || (z | *Z; e | Ereignis) -> Antwort\n"                                                       \
    "{\n"                                                                                            \
    "  weiche e\n"                                                                                   \
    "  {\n"                                                                                          \
    "    /PhaseBegonnen(a) => {\n"                                                                   \
    "      z/n = z/n + 1.\n"                                                                         \
    "      #ausgabe a/phase\n"                                                                       \
    "      weiche a/phase { /Semantik => { wenn z/art == 2 { ergo /Abbrechen. } } sonst => { } }\n"  \
    "      wenn z/art == 3 { z/bank/FügeDateiHinzu(»x«). }\n"                                        \
    "    }\n"                                                                                        \
    "    /PhaseBeendet(*) => { }\n"                                                                  \
    "    /Diagnose(m) => { #ausgabe m wenn z/art == 1 { ergo /Verbraucht. } }\n"                     \
    "    /Fertig(f) => { #ausgabe f }\n"                                                             \
    "    sonst => { }\n"                                                                             \
    "  }\n"                                                                                          \
    "  ergo /Weiter.\n"                                                                              \
    "}\n"

static w32
qs_wb_schreiben(BIS_betriebssystem_t* bs, const char* pfad, const char* inhalt)
{
    return bis_bs_datei_schreiben(bs, bis_text((char*)pfad), bis_text((char*)inhalt));
}

// Führt e/sss mit höchstens sechs weiteren Argumenten aus; `ausgabe` erhält stdout und stderr
static w32
qs_wb_lauf(BIS_betriebssystem_t* bs, const char* const* argumente, g32 anzahl, g32* code, char* ausgabe)
{
    const char* args[8] = { QS_WB_ERSTELLER };
    for (g32 i = 0; i < anzahl && i < 6; ++i)
    {
        args[1 + i] = argumente[i];
    }
    g64 länge = 0;
    memset(ausgabe, 0, QS_WB_AUSGABE_GRÖSSE);
    return bis_bs_prozess_ausführen(bs, args, 1 + anzahl, code, ausgabe, QS_WB_AUSGABE_GRÖSSE, &länge);
}

Prüfung_Ergebnis
werkbank_prüfer_ereignisse_prüfen(BIS_betriebssystem_t* bs)
{
    static const char programm[] = QS_WB_KOPF
        "Ausführen || () -> G32\n"
        "{\n"
        "  z | Z = {}.\n"
        "  bank |= NeueWerkbank(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  bank/Abonniere(B; &z).\n"
        "  #ausgabe bank/Baue()\n"
        "  #ausgabe z/n > 0\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ziel.sss", qs_wb_ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", programm), "Bauskript schreiben");

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "e/qs_wb_bau.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Das Bauskript muss durchlaufen");
    const char* phasen[] = { "/Lexen", "/Parsen", "/Semantik", "/Erstellungszeit", "/IR", "/Backend", "/Ausführung" };
    const char* rest = ausgabe;
    for (g32 i = 0; i < 7; ++i)
    {
        rest = strstr(rest, phasen[i]);
        TEST_ANNAHME(rest != NULL, "Phase fehlt oder steht an falscher Stelle");
    }
    TEST_ANNAHME(strstr(ausgabe, "»aus dem Ziel«") != NULL, "Ausgabe des Ziels fehlt");
    TEST_ANNAHME(strstr(ausgabe, "/erfolg = wahr; /ausgabe = »«; /hat_rückgabe = wahr; /rückgabe = 7") != NULL,
        "Ereignis »Fertig« ist falsch");

    // Mit Optimierung bleiben Rufe und Rückrufe erhalten
    const char* optimiert[] = { "--modus", "schnell", "e/qs_wb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, optimiert, 3, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Optimiertes Bauskript muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "/rückgabe = 7") != NULL, "»Fertig« fehlt nach der Optimierung");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
werkbank_prüfer_exe_prüfen(BIS_betriebssystem_t* bs)
{
    static const char a[] = "Ausführen || () -> G32 { #ausgabe Doppelt(21) ergo 0. }\n";
    static const char b[] = "Doppelt || (n | G32) -> G32 { ergo n * 2. }\n";
    static const char programm[] = QS_WB_KOPF
        "Bauen || () -> Bool\n"
        "{\n"
        "  z | Z = {}.\n"
        "  bank |= NeueWerkbank(»exe«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/einstellungen/backend = /X64.\n"
#if defined(_WIN32) || defined(WIN32)
        "  bank/einstellungen/ausgabe = »qs_wb_programm.exe«.\n"
#else
        "  bank/einstellungen/ausgabe = »qs_wb_programm«.\n"
#endif
        "  bank/FügeDateiHinzu(»qs_wb_a.sss«).\n"
        "  bank/FügeDateiHinzu(»qs_wb_b.sss«).\n"
        "  bank/Abonniere(B; &z).\n"
        "  ergo bank/Baue().\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  ok |= #! Bauen().\n"
        "  #ausgabe ok\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_a.sss", a), "a schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_b.sss", b), "b schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", programm), "Bauskript schreiben");
    bis_bs_datei_löschen(bs, bis_text(QS_WB_PROGRAMM));

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "e/qs_wb_bau.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Das Bauskript muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "/Linken") != NULL, "Phase »Linken« fehlt");
    TEST_ANNAHME(strstr(ausgabe, "/erfolg = wahr") != NULL, "Bau gescheitert");

    const char* programm_args[] = { QS_WB_PROGRAMM };
    g64 länge = 0;
    memset(ausgabe, 0, sizeof(ausgabe));
    TEST_ANNAHME(bis_bs_prozess_ausführen(bs, programm_args, 1, &code, ausgabe, (g64)sizeof(ausgabe), &länge),
        "Gebaute Datei starten");
    TEST_ANNAHME_GL_G32(0, code, "Gebautes Programm muss mit 0 enden");
    TEST_ANNAHME(strstr(ausgabe, "42") != NULL, "Ausgabe des gebauten Programms fehlt");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
werkbank_prüfer_antworten_prüfen(BIS_betriebssystem_t* bs)
{
    static const char kaputt[] = "Ausführen || () -> G32 { x | G32 = »nein«. ergo 0. }\n";
    static const char programm[] = QS_WB_KOPF
        "Bau || (datei | Text; art | G32)\n"
        "{\n"
        "  z | Z = {}.\n"
        "  bank |= NeueWerkbank(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(datei).\n"
        "  z/art = art.\n"
        "  bank/Abonniere(B; &z).\n"
        "  #ausgabe bank/Baue()\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  #ausgabe »fall weiter«\n"
        "  Bau(»e/qs_wb_kaputt.sss«; 0).\n"
        "  #ausgabe »fall verbraucht«\n"
        "  Bau(»e/qs_wb_kaputt.sss«; 1).\n"
        "  #ausgabe »fall abbruch«\n"
        "  Bau(»e/qs_wb_ziel.sss«; 2).\n"
        "  #ausgabe »fall fehlt«\n"
        "  Bau(»e/qs_wb_gibt_es_nicht.sss«; 0).\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ziel.sss", qs_wb_ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_kaputt.sss", kaputt), "Fehlerziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", programm), "Bauskript schreiben");

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "e/qs_wb_bau.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Fehler im Ziel beenden das Bauskript nicht");

    TEST_ANNAHME(strstr(ausgabe, "/schwere = /Fehler") != NULL, "Ereignis »Diagnose« fehlt");
    TEST_ANNAHME(strstr(ausgabe, "/zeile = 1") != NULL, "Zeile der Diagnose fehlt");
    // Die Standardausgabe der Diagnose (»[E0016]«) kommt genau einmal: im Fall »weiter«
    const char* erste = strstr(ausgabe, "[E0016]");
    TEST_ANNAHME(erste != NULL, "Diagnose wird ohne »Verbraucht« nicht ausgegeben");
    TEST_ANNAHME(strstr(erste + 1, "[E0016]") == NULL, "»Verbraucht« unterdrückt die Ausgabe nicht");

    const char* abbruch = strstr(ausgabe, "fall abbruch");
    const char* fehlt = strstr(ausgabe, "fall fehlt");
    TEST_ANNAHME(abbruch != NULL && fehlt != NULL, "Fälle fehlen");
    const char* ir = strstr(abbruch, "/IR");
    TEST_ANNAHME(ir == NULL || ir > fehlt, "Nach »Abbrechen« wird weitergebaut");
    TEST_ANNAHME(strstr(abbruch, "unwahr") != NULL, "»Baue« muss nach dem Abbruch unwahr liefern");
    TEST_ANNAHME(strstr(fehlt, "konnte nicht eingelesen werden") != NULL, "Fehlende Datei wird nicht gemeldet");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
werkbank_prüfer_grenzen_prüfen(BIS_betriebssystem_t* bs)
{
    static const char bauskript[] = QS_WB_KOPF
        "Bauen || () -> Bool\n"
        "{\n"
        "  bank |= NeueWerkbank(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  ergo bank/Baue().\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  ok |= #! Bauen().\n"
        "  #ausgabe ok\n"
        "  ergo 0.\n"
        "}\n";
    static const char gesperrt[] = QS_WB_KOPF
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= NeueWerkbank(»w«).\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  z | Z = {}.\n"
        "  z/art = 3. z/bank = bank.\n"
        "  bank/Abonniere(B; &z).\n"
        "  #ausgabe bank/Baue()\n"
        "  ergo 0.\n"
        "}\n";
    static const char tief[] =
        "#lade \"std/ersteller.sss\"\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= NeueWerkbank(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_bau.sss«).\n"
        "  #ausgabe bank/Baue()\n"
        "  ergo 0.\n"
        "}\n";
    static const char typen[] = QS_WB_KOPF
        "Ausführen || () -> G32\n"
        "{\n"
        "  n | G32.\n"
        "  z | Z = {}.\n"
        "  bank |= NeueWerkbank(»w«).\n"
        "  bank/Abonniere(B; &n).\n"
        "  bank/Abonniere(B; z).\n"
        "  bank/Abonniere(B).\n"
        "  ergo 0.\n"
        "}\n";
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ziel.sss", qs_wb_ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", bauskript), "Bauskript schreiben");

    const char* prüfen[] = { "--check", "e/qs_wb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, prüfen, 2, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "»--check« eines Bauskripts gelingt");
    TEST_ANNAHME(strstr(ausgabe, "benutzt eine Werkbank") != NULL, "Hinweis zum übersprungenen »#!« fehlt");
    TEST_ANNAHME(strstr(ausgabe, "aus dem Ziel") == NULL, "»--check« darf nichts bauen");

    // Die Werkbank hat eigene Rechte: »--ohne-fremd« am äußeren Lauf hindert sie nicht
    const char* ohne_fremd[] = { "--ohne-fremd", "e/qs_wb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, ohne_fremd, 2, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "»--ohne-fremd« verbietet keine Werkbank");
    TEST_ANNAHME(strstr(ausgabe, "aus dem Ziel") != NULL, "Werkbank lief nicht");

    // Nativ: nur in »#!« benutzt geht, zur Laufzeit erreichbar nicht
    // Eigene Zieldatei: die eben gestartete aus der exe-Prüfung kann noch gesperrt sein
    const char* nativ[] = { "--backend", "x64", "-o", "e/qs_wb_nativ.exe", "e/qs_wb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, nativ, 5, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Werkbank nur in »#!« baut auch nativ");

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", gesperrt), "Sperrfall schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, nativ, 5, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Zur Laufzeit erreichbare Werkbank baut nicht nativ");
    TEST_ANNAHME(strstr(ausgabe, "nicht in nativ") != NULL, "Meldung zum nativen Bau fehlt");

    const char* lauf[] = { "e/qs_wb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, lauf, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Änderung während »Baue« ist ein Fehler");
    TEST_ANNAHME(strstr(ausgabe, "ist die Werkbank gesperrt") != NULL, "Meldung zur Sperre fehlt");

    // Ein Programm, das sich selbst in Werkbänken baut, endet an der Tiefengrenze
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", tief), "Tiefenfall schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, lauf, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Die äußeren Werkbänke laufen weiter");
    TEST_ANNAHME(strstr(ausgabe, "höchstens 8 Ebenen") != NULL, "Meldung zur Tiefe fehlt");

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", typen), "Typfall schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, prüfen, 2, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Falsche Abos sind Fehler");
    TEST_ANNAHME(strstr(ausgabe, "nicht kompatibel") != NULL, "Falscher Zustandstyp wird nicht gemeldet");
    TEST_ANNAHME(strstr(ausgabe, "ist ein Zeiger") != NULL, "Zustand ohne Zeiger wird nicht gemeldet");
    TEST_ANNAHME(strstr(ausgabe, "erwartet eine Routine") != NULL, "Fehlendes Argument wird nicht gemeldet");
    return prüfung_ergebnis_erfolg();
}

// Die Schrittgrenze der VM gilt nicht für den gewöhnlichen Lauf (sss-v46)
Prüfung_Ergebnis
werkbank_prüfer_lange_läufe_prüfen(BIS_betriebssystem_t* bs)
{
    char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_lang.sss",
        "Ausführen || () -> G32 { n | G32 = 0. für i | 0..5000000 { n += 1. } ergo n : 1000000. }\n"),
        "Quelle schreiben");
    const char* args[] = { "e/qs_wb_lang.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe) && code == 0, "Lauf mit über 10 Mio. Befehlen");
    TEST_ANNAHME(strstr(ausgabe, "Ergebnis: 5") != NULL, "Ergebnis des langen Laufs");

    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_lang.sss"));
    return prüfung_ergebnis_erfolg();
}

// Statistik-Ereignisse (sss-ew0.1): Module, Routinen, Durchläufe und Backend; mit vier Fäden dieselbe Folge
Prüfung_Ergebnis
werkbank_prüfer_statistik_prüfen(BIS_betriebssystem_t* bs)
{
    static const char hilfe[] = "Doppelt || (n | G32) -> G32 { ergo n * 2. }\n";
    static const char lade[] = "DREI || 3.\n";
    static const char ziel[] =
        "#lade \"qs_wb_lade.sss\"\n"
        "Hilfe || #import \"qs_wb_hilfe.sss\".\n"
        "Wähle || (n | G32) -> G32\n"
        "{\n"
        "  wenn n > 3 { ergo 1. }\n"
        "  sonst wenn n > 1 { ergo 2. }\n"
        "  ergo 3.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo Wähle(5) + Hilfe/Doppelt(2) - 2 - DREI. }\n";
    static const char programm[] =
        "#lade \"std/ersteller.sss\"\n"
        "#lade \"std/text.sss\"\n"
        "#lade \"std/ea.sss\"\n"
        "Z || schablone { t | Textwirt. negativ | Bool. }\n"
        "Zeile || (z | *Z; format | Text; werte | ..*dyn Formatierbar)\n"
        "{\n"
        "  f |= z/t/FormatiereIn(format; ..werte).\n"
        "  z/t/AnhängenText(»\\n«).\n"
        "}\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /ModulGeladen(m) => {\n"
        "      art |= weiche m/art { /Lade => »lade«. /Import => »import«. }.\n"
        "      Zeile(z; »M {} {}«; art; m/name).\n"
        "    }\n"
        "    /RoutineGeprüft(r) => {\n"
        "      wenn r/dauer/AlsNanosekunden() < 0 { z/negativ = wahr. }\n"
        "      Zeile(z; »G {} {}«; r/name; r/zeile).\n"
        "    }\n"
        "    /RoutineErzeugt(r) => { Zeile(z; »E {} {}«; r/name; r/komplexität). }\n"
        "    /Durchlauf(d) => {\n"
        "      wenn d/dauer/AlsNanosekunden() < 0 { z/negativ = wahr. }\n"
        "      Zeile(z; »D {} {}«; d/pass; d/routine).\n"
        "    }\n"
        "    /RoutineÜbersetzt(u) => {\n"
        "      backend |= weiche u/backend { /Vm => »vm«. /X64 => »x64«. }.\n"
        "      Zeile(z; »U {} {} {}«; u/routine; backend; u/bytes > 0).\n"
        "    }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Bauen || (fäden | G32; z | *Z) -> Bool\n"
        "{\n"
        "  bank |= NeueWerkbank(»stat«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/einstellungen/modus = /Schnell.\n"
        "  bank/einstellungen/fäden = fäden.\n"
        "  bank/FügeDateiHinzu(»qs_wb_stat.sss«).\n"
        "  bank/Abonniere(B; z).\n"
        "  ergo bank/Baue().\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  eins | Z.\n"
        "  vier | Z.\n"
        "  #ausgabe Bauen(1; &eins)\n"
        "  #ausgabe Bauen(4; &vier)\n"
        "  AusgabeZeile(»{}«; eins/t/AlsText()).\n"
        "  AusgabeZeile(»gleich {}«; eins/t/AlsText() == vier/t/AlsText()).\n"
        "  AusgabeZeile(»negativ {}«; eins/negativ ∨ vier/negativ).\n"
        "  eins/t/Freigeben().\n"
        "  vier/t/Freigeben().\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_hilfe.sss", hilfe), "Hilfe schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_lade.sss", lade), "Ladedatei schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_stat.sss", ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", programm), "Bauskript schreiben");

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "e/qs_wb_bau.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Das Bauskript muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "M import qs_wb_hilfe.sss") != NULL, "»ModulGeladen« für #import fehlt");
    TEST_ANNAHME(strstr(ausgabe, "M lade qs_wb_lade.sss") != NULL, "»ModulGeladen« für #lade fehlt");
    TEST_ANNAHME(strstr(ausgabe, "G Wähle 3") != NULL, "»RoutineGeprüft« mit Zeile fehlt");
    TEST_ANNAHME(strstr(ausgabe, "E Wähle 3") != NULL, "»RoutineErzeugt« mit Komplexität 3 fehlt");
    TEST_ANNAHME(strstr(ausgabe, "D mem2reg Wähle") != NULL, "»Durchlauf« mem2reg fehlt");
    TEST_ANNAHME(strstr(ausgabe, "D toter_code Wähle") != NULL, "»Durchlauf« toter_code fehlt");
    TEST_ANNAHME(strstr(ausgabe, "U Wähle vm wahr") != NULL, "»RoutineÜbersetzt« fehlt");
    TEST_ANNAHME(strstr(ausgabe, "gleich wahr") != NULL, "Mit vier Fäden kommen die Ereignisse anders");
    TEST_ANNAHME(strstr(ausgabe, "negativ unwahr") != NULL, "Eine Dauer ist negativ");

    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_hilfe.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_lade.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_stat.sss"));
    return prüfung_ergebnis_erfolg();
}

// Deklarationen als `*Selbst/Symbol`, `Module()`, Zeigergleichheit und Lebensdauer bis `Zerstöre` (sss-ew0.2)
Prüfung_Ergebnis
werkbank_prüfer_deklarationen_prüfen(BIS_betriebssystem_t* bs)
{
    static const char modul[] =
        "Helfer || schablone { wert | G32. }\n"
        "Hilf || (h | *Helfer) -> G32 { ergo h/wert. }\n";
    static const char ziel[] =
        "M || #import \"qs_wb_dekl_mod.sss\".\n"
        "Nennbar || vertrag { Name || (*ego) -> G32. }\n"
        "#marke wichtig\n"
        "Knoten || schablone { wert | G32. nächster | *Knoten. }\n"
        "Roh || vereinigung { g | G32. d | D32. }\n"
        "Farbe || variante { Rot. Grün | G32. }\n"
        "Kiste || [T] schablone { inhalt | T. }\n"
        "impl Knoten { Wert || (*ego) -> G32 { ergo ego/wert. } }\n"
        "impl Nennbar für Knoten { Name || (*ego) -> G32 { ergo ego/wert. } }\n"
        "Ausführen || () -> G32 { h | M/Helfer = { /wert = 1 }. ergo M/Hilf(&h). }\n";

    static const char prüf_skript[] =
        "#lade \"std/ersteller.sss\"\n"
        "#lade \"std/kern.sss\"\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Z || schablone\n"
        "{\n"
        "  bank       | *Werkbank.\n"
        "  knoten     | Option[*Selbst/Symbol].\n"
        "  wert_m     | Option[*Selbst/Symbol].\n"
        "  im_rückruf | G32.\n"
        "  anzahl     | G32.\n"
        "}\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /Deklaration(d) =>\n"
        "    {\n"
        "      z/anzahl += 1.\n"
        "      sym |= d/symbol.\n"
        "      wenn sym/name == »Knoten«\n"
        "      {\n"
        "        z/knoten = /Etwas(sym).\n"
        "        z/im_rückruf = G32(z/bank/Deklarationen()/länge).\n"
        "      }\n"
        "      wenn sym/name == »Wert« { z/wert_m = /Etwas(sym). }\n"
        "    }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= NeueWerkbank(»dekl«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/FügeDateiHinzu(»qs_wb_dekl_ziel.sss«).\n"
        "  z | Z = { /bank = &bank; /knoten = /Nichts; /wert_m = /Nichts }.\n"
        "  bank/Abonniere(B; &z).\n"
        "  ok |= bank/Baue().\n"
        "  annahme(ok ∧ z/anzahl >= 10 ∧ z/im_rückruf > 0).\n"
        "\n"
        "  ## Abfragen nach »Baue« bis »Zerstöre«: gleiches Symbol, gleicher Zeiger\n"
        "  dekls |= bank/Deklarationen().\n"
        "  annahme(G32(dekls/länge) == z/anzahl).\n"
        "  knoten_gefunden | Bool = unwahr.\n"
        "  roh_gefunden | Bool = unwahr.\n"
        "  farbe_gefunden | Bool = unwahr.\n"
        "  vertrag_gefunden | Bool = unwahr.\n"
        "  kiste_gefunden | Bool = unwahr.\n"
        "  für s | dekls\n"
        "  {\n"
        "    wenn s/name == »Knoten«\n"
        "    {\n"
        "      weiche z/knoten { /Etwas(k) => { annahme(s == k). } /Nichts => { annahme(unwahr). } }\n"
        "      annahme(s/marken/länge == 1 ∧ s/marken[0] == »wichtig«).\n"
        "      annahme(s/methoden/länge == 2 ∧ s/verträge/länge == 1).\n"
        "      weiche s/art\n"
        "      {\n"
        "        /Schablone(felder) =>\n"
        "        {\n"
        "          annahme(felder/länge == 2 ∧ felder[1]/name == »nächster«).\n"
        "          ## Zyklischer Verweis *Knoten -> Knoten zeigt auf denselben Zeiger\n"
        "          weiche felder[1]/typ/art\n"
        "          {\n"
        "            /Zeiger { /ziel; /mehrfach } => { annahme(ziel == s ∧ ¬mehrfach). }\n"
        "            sonst => { annahme(unwahr). }\n"
        "          }\n"
        "        }\n"
        "        sonst => { annahme(unwahr). }\n"
        "      }\n"
        "      knoten_gefunden = wahr.\n"
        "    }\n"
        "    wenn s/name == »Roh« { weiche s/art { /Vereinigung(f) => { annahme(f/länge == 2). roh_gefunden = wahr. } sonst => { } } }\n"
        "    wenn s/name == »Farbe« { weiche s/art { /Variante(e) => { annahme(e/länge == 2). farbe_gefunden = wahr. } sonst => { } } }\n"
        "    wenn s/name == »Nennbar« { weiche s/art { /Vertrag(v) => { annahme(v/methoden/länge == 1). vertrag_gefunden = wahr. } sonst => { } } }\n"
        "    wenn s/name == »Kiste« { weiche s/art { /Generisch => { kiste_gefunden = wahr. } sonst => { } } }\n"
        "  }\n"
        "  annahme(knoten_gefunden ∧ roh_gefunden ∧ farbe_gefunden ∧ vertrag_gefunden ∧ kiste_gefunden).\n"
        "\n"
        "  ## Module(): Hauptmodul + importiertes Modul, derselbe Zeiger für Knoten\n"
        "  mods |= bank/Module().\n"
        "  annahme(mods/länge == 2).\n"
        "  mod_knoten | Bool = unwahr.\n"
        "  mod_helfer | Bool = unwahr.\n"
        "  für m | mods\n"
        "  {\n"
        "    weiche m/art\n"
        "    {\n"
        "      /Modul(symbole) =>\n"
        "      {\n"
        "        für ms | symbole\n"
        "        {\n"
        "          wenn ms/name == »Knoten«\n"
        "          {\n"
        "            weiche z/knoten { /Etwas(k) => { annahme(ms == k). } /Nichts => { annahme(unwahr). } }\n"
        "            mod_knoten = wahr.\n"
        "          }\n"
        "          wenn ms/name == »Helfer« { mod_helfer = wahr. }\n"
        "        }\n"
        "      }\n"
        "      sonst => { annahme(unwahr). }\n"
        "    }\n"
        "  }\n"
        "  annahme(mod_knoten ∧ mod_helfer).\n"
        "\n"
        "  ## Auch ohne Abonnent liefern Deklarationen() und Module() nach »Baue« Ergebnisse\n"
        "  ohne |= NeueWerkbank(»ohne_abo«).\n"
        "  final ohne/Zerstöre().\n"
        "  ohne/FügeQuelltextHinzu(»kurz.sss«; »S || schablone { a | G32. } Ausführen || () -> G32 { ergo 0. }«).\n"
        "  annahme(ohne/Baue()).\n"
        "  d2 |= ohne/Deklarationen().\n"
        "  m2 |= ohne/Module().\n"
        "  annahme(d2/länge == 2 ∧ m2/länge == 1).\n"
        "  #ausgabe »dekl_ok«\n"
        "  ergo 0.\n"
        "}\n";

    // Zugriff auf `*Selbst/Symbol` nach `Zerstöre`: Laufzeitfehler (ohne und mit fremdem Code)
    static const char nach_zerstöre_rein[] =
        "#lade \"std/ersteller.sss\"\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= NeueWerkbank(»tot«).\n"
        "  bank/FügeQuelltextHinzu(»a.sss«; »A || schablone { x | G32. } Ausführen || () -> G32 { ergo 0. }«).\n"
        "  ok |= bank/Baue().\n"
        "  annahme(ok).\n"
        "  sym |= bank/Deklarationen()[0].\n"
        "  bank/Zerstöre().\n"
        "  #ausgabe sym/name\n"
        "  ergo 0.\n"
        "}\n";
    static const char nach_zerstöre_fremd[] =
        "#lade \"std/ersteller.sss\"\n"
        "#lade \"std/ea.sss\"\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= NeueWerkbank(»tot«).\n"
        "  bank/FügeQuelltextHinzu(»a.sss«; »A || schablone { x | G32. } Ausführen || () -> G32 { ergo 0. }«).\n"
        "  ok |= bank/Baue().\n"
        "  annahme(ok).\n"
        "  sym |= bank/Deklarationen()[0].\n"
        "  bank/Zerstöre().\n"
        "  AusgabeZeile(»{}«; sym/name).\n"
        "  ergo 0.\n"
        "}\n";

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_mod.sss", modul), "Modul schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_ziel.sss", ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_bau.sss", prüf_skript), "Prüfskript schreiben");

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    const char* args1[] = { "e/qs_wb_dekl_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args1, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Deklarations-Prüfskript muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "dekl_ok") != NULL, "Abschlussmarke fehlt");

    // Zugriff nach Zerstöre ohne fremden Code (geprüfter VM-Speicher)
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_tot.sss", nach_zerstöre_rein), "Tot-Skript (rein) schreiben");
    const char* args2[] = { "e/qs_wb_dekl_tot.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args2, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Zugriff auf Symbol nach Zerstöre (rein) muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "Ungültiger Speicherzugriff") != NULL, "Speicherfehler-Meldung fehlt (rein)");

    // Zugriff nach Zerstöre mit fremdem Code (ungeprüfter VM-Speicher)
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_tot.sss", nach_zerstöre_fremd), "Tot-Skript (fremd) schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, args2, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Zugriff auf Symbol nach Zerstöre (fremd) muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "Ungültiger Speicherzugriff") != NULL, "Speicherfehler-Meldung fehlt (fremd)");

    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_mod.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_ziel.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_bau.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_tot.sss"));
    return prüfung_ergebnis_erfolg();
}

// `FügeQuelltextHinzu`, `SpeiseEin`, mehrrundige Einspeisung, Namen in Diagnosen, Sperre & 64-Runden-Grenze
Prüfung_Ergebnis
werkbank_prüfer_einspeisen_prüfen(BIS_betriebssystem_t* bs)
{
    // 1. Generator + Ketten-Einspeisung über 2 Runden + Diagnosenamen (benannt und <generiert:N>) + 64-Runden-Grenze
    static const char skript[] =
        "#lade \"std/ersteller.sss\"\n"
        "#lade \"std/text.sss\"\n"
        "#lade \"std/ea.sss\"\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Z || schablone { bank | *Werkbank. runde | G32. lex_gen | Bool. dekl_gen | Bool. modus | G32. }\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /PhaseBegonnen(a) =>\n"
        "    {\n"
        "      weiche a/phase\n"
        "      {\n"
        "        /Lexen => { wenn a/datei == »runde1.sss« { z/lex_gen = wahr. } }\n"
        "        /IR => { wenn z/modus == 2 { z/bank/SpeiseEin(»zu_spät.sss«; »X || 1.«). } }\n"
        "        sonst => { }\n"
        "      }\n"
        "    }\n"
        "    /Deklaration(d) =>\n"
        "    {\n"
        "      wenn z/modus == 0\n"
        "      {\n"
        "        ## Runde 1: auf `#marke kette` reagiert der Generator mit einer zweiten `#marke`-Schablone\n"
        "        für m | d/symbol/marken\n"
        "        {\n"
        "          wenn m == »kette«\n"
        "          {\n"
        "            z/bank/SpeiseEin(»runde1.sss«; »#marke ende\\nZweiter || schablone { b | G32. }\\n«).\n"
        "          }\n"
        "          wenn m == »ende«\n"
        "          {\n"
        "            z/bank/SpeiseEin(»runde2.sss«; »Summe || (a | G32; b | G32) -> G32 { ergo a + b. }\\n«).\n"
        "          }\n"
        "        }\n"
        "        wenn d/symbol/name == »Summe« { z/dekl_gen = wahr. }\n"
        "      }\n"
        "      sonst wenn z/modus == 1\n"
        "      {\n"
        "        ## Endlosschleife: jede Deklaration speist eine neue ein -> Abbruch bei 64 Runden\n"
        "        z/runde += 1.\n"
        "        t | Textwirt.\n"
        "        final t/Freigeben().\n"
        "        f |= t/FormatiereIn(»R_{} || schablone {{ x | G32. }}\\n«; z/runde).\n"
        "        z/bank/SpeiseEin(»«; t/AlsText()).\n"
        "      }\n"
        "    }\n"
        "    /Diagnose(m) => { AusgabeZeile(»DIAG [{}] {}«; m/datei; m/text). ergo /Verbraucht. }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  ## Fall 1: Ketten-Einspeisung über zwei Runden + FügeQuelltextHinzu\n"
        "  b1 |= NeueWerkbank(»kette«).\n"
        "  final b1/Zerstöre().\n"
        "  b1/FügeQuelltextHinzu(»start.sss«; »#marke kette\\nErster || schablone { a | G32. }\\n«).\n"
        "  b1/FügeQuelltextHinzu(»haupt.sss«; »Ausführen || () -> G32 { z | Zweiter = { /b = 40 }. ergo Summe(2; z/b). }\\n«).\n"
        "  z1 | Z = { /bank = &b1; /modus = 0 }.\n"
        "  b1/Abonniere(B; &z1).\n"
        "  ok1 |= b1/Baue().\n"
        "  annahme(ok1 ∧ z1/lex_gen ∧ z1/dekl_gen).\n"
        "\n"
        "  ## Fall 2: Diagnosen in benanntem und namenlosem (<generiert:1>) Quelltext\n"
        "  b2 |= NeueWerkbank(»diag«).\n"
        "  final b2/Zerstöre().\n"
        "  b2/FügeQuelltextHinzu(»«; »Ausführen || () -> G32 { x | G32 = \"falsch\". ergo 0. }\\n«).\n"
        "  z2 | Z = { /bank = &b2; /modus = 3 }.\n"
        "  b2/Abonniere(B; &z2).\n"
        "  ok2 |= b2/Baue().\n"
        "  annahme(¬ok2).\n"
        "\n"
        "  ## Fall 3: 64-Runden-Grenze\n"
        "  b3 |= NeueWerkbank(»grenze«).\n"
        "  final b3/Zerstöre().\n"
        "  b3/FügeQuelltextHinzu(»loop.sss«; »S0 || schablone { x | G32. }\\nAusführen || () -> G32 { ergo 0. }\\n«).\n"
        "  z3 | Z = { /bank = &b3; /modus = 1 }.\n"
        "  b3/Abonniere(B; &z3).\n"
        "  ok3 |= b3/Baue().\n"
        "  annahme(¬ok3).\n"
        "  AusgabeZeile(»einspeisen_ok«).\n"
        "  ergo 0.\n"
        "}\n";

    static const char zu_spät_skript[] =
        "#lade \"std/ersteller.sss\"\n"
        "Z || schablone { bank | *Werkbank. }\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /PhaseBegonnen(a) => { weiche a/phase { /IR => { z/bank/SpeiseEin(»x.sss«; »Y || 1.«). } sonst => { } } }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  b |= NeueWerkbank(»spät«).\n"
        "  final b/Zerstöre().\n"
        "  b/FügeQuelltextHinzu(»a.sss«; »Ausführen || () -> G32 { ergo 0. }«).\n"
        "  z | Z = { /bank = &b }.\n"
        "  b/Abonniere(B; &z).\n"
        "  #ausgabe b/Baue()\n"
        "  ergo 0.\n"
        "}\n";

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ein_bau.sss", skript), "Einspeisen-Skript schreiben");
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    const char* args1[] = { "e/qs_wb_ein_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args1, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Einspeisen-Prüfskript muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "DIAG [<generiert:1>]") != NULL, "Namenloser Quelltext muss <generiert:1> nennen");
    TEST_ANNAHME(strstr(ausgabe, "Maximale Rundenanzahl (64)") != NULL, "64-Runden-Grenze nicht gemeldet");
    TEST_ANNAHME(strstr(ausgabe, "einspeisen_ok") != NULL, "Abschlussmarke fehlt");

    // SpeiseEin nach der Semantik (in /IR) ist ein Laufzeitfehler
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ein_spät.sss", zu_spät_skript), "Zu-spät-Skript schreiben");
    const char* args2[] = { "e/qs_wb_ein_spät.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args2, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "SpeiseEin nach der Semantik muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "bis zum Ende der Semantik erlaubt") != NULL, "Meldung für zu spätes SpeiseEin fehlt");

    // Beispiel d/beispiel_werkbank_generator.sss ebenfalls prüfen
    const char* args3[] = { "d/beispiel_werkbank_generator.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args3, 1, &code, ausgabe), "Generator-Beispiel starten");
    TEST_ANNAHME_GL_G32(0, code, "d/beispiel_werkbank_generator.sss muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "\"name\": \"Ada\"") != NULL, "JSON-Ausgabe des Generators fehlt");

    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_ein_bau.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_ein_spät.sss"));
    return prüfung_ergebnis_erfolg();
}

static void
werkbank_prüfer_prüfung_ausführen(
    BIS_betriebssystem_t* bs, Werkbank_Prüfer* prüfer, BIS_text_t name, Werkbank_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(bs));
}

Werkbank_Prüfer
werkbank_prüfer(void)
{
    Werkbank_Prüfer erg = {0};
    return erg;
}

void
werkbank_prüfer_alle_prüfungen_ausführen(BIS_betriebssystem_t* bs, Werkbank_Prüfer* prüfer, FILE* ausgabe)
{
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Abo, Phasen und »Fertig«"), werkbank_prüfer_ereignisse_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: exe aus zwei Dateien über »#!«"), werkbank_prüfer_exe_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Diagnosen, Verbraucht und Abbrechen"), werkbank_prüfer_antworten_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: --check, Rechte, nativ, Sperre, Tiefe, Typen"), werkbank_prüfer_grenzen_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Statistik-Ereignisse, auch mit Fäden"), werkbank_prüfer_statistik_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Deklarationen, Module und Lebensdauer"), werkbank_prüfer_deklarationen_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Quelltext hinzufügen und einspeisen"), werkbank_prüfer_einspeisen_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Kommandozeile: Lauf ohne Schrittgrenze"), werkbank_prüfer_lange_läufe_prüfen, ausgabe);
}
