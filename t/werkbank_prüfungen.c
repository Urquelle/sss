// Prüfungen für Werkbänke (sss-5cq, k/workbench.md). Sie rufen den gebauten Ersteller e/sss auf.
#include "werkbank_prüfungen.h"

#include "spf/asb.h"
#include "spf/lexer.h"
#include "spf/schöpfer.h"
#include "spf/syntax.h"
#include "spf/werkbank.h"

#include <ctype.h>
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
    "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"                                                                   \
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
        "  bank |= Werkbank/Neu(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  bank/Abonniere(B; &z).\n"
        "  #ausgabe bank/Erstellen()\n"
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
        "  bank |= Werkbank/Neu(»exe«).\n"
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
        "  ergo bank/Erstellen().\n"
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
        "  bank |= Werkbank/Neu(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(datei).\n"
        "  z/art = art.\n"
        "  bank/Abonniere(B; &z).\n"
        "  #ausgabe bank/Erstellen()\n"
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
        "  bank |= Werkbank/Neu(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  ergo bank/Erstellen().\n"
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
        "  bank |= Werkbank/Neu(»w«).\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  z | Z = {}.\n"
        "  z/art = 3. z/bank = bank.\n"
        "  bank/Abonniere(B; &z).\n"
        "  #ausgabe bank/Erstellen()\n"
        "  ergo 0.\n"
        "}\n";
    static const char tief[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= Werkbank/Neu(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_bau.sss«).\n"
        "  #ausgabe bank/Erstellen()\n"
        "  ergo 0.\n"
        "}\n";
    static const char typen[] = QS_WB_KOPF
        "Ausführen || () -> G32\n"
        "{\n"
        "  n | G32.\n"
        "  z | Z = {}.\n"
        "  bank |= Werkbank/Neu(»w«).\n"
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
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/text.sss\".\n"
        "#import \"std/ea.sss\".\n"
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
        "      backend |= weiche u/backend { /Vm => »vm«. /X64 => »x64«. /Erweiterung(name) => name. }.\n"
        "      Zeile(z; »U {} {} {}«; u/routine; backend; u/bytes > 0).\n"
        "    }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Bauen || (fäden | G32; z | *Z) -> Bool\n"
        "{\n"
        "  bank |= Werkbank/Neu(»stat«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/einstellungen/modus = /Schnell.\n"
        "  bank/einstellungen/fäden = fäden.\n"
        "  bank/FügeDateiHinzu(»qs_wb_stat.sss«).\n"
        "  bank/Abonniere(B; z).\n"
        "  ergo bank/Erstellen().\n"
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
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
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
        "  bank |= Werkbank/Neu(»dekl«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/FügeDateiHinzu(»qs_wb_dekl_ziel.sss«).\n"
        "  z | Z = { /bank = &bank; /knoten = /Nichts; /wert_m = /Nichts }.\n"
        "  bank/Abonniere(B; &z).\n"
        "  ok |= bank/Erstellen().\n"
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
        "  ohne |= Werkbank/Neu(»ohne_abo«).\n"
        "  final ohne/Zerstöre().\n"
        "  ohne/FügeQuelltextHinzu(»kurz.sss«; »S || schablone { a | G32. } Ausführen || () -> G32 { ergo 0. }«).\n"
        "  annahme(ohne/Erstellen()).\n"
        "  d2 |= ohne/Deklarationen().\n"
        "  m2 |= ohne/Module().\n"
        "  annahme(d2/länge == 2 ∧ m2/länge == 1).\n"
        "\n"
        "  ## Zwei Ausprägungen eines Moduls, zwei Module mit derselben Datei per #lade: eigene Namen, Typen und\n"
        "  ## Routinen (sss-by8.6, sss-by8.11, sss-by8.12)\n"
        "  zwei |= Werkbank/Neu(»ausprägungen«).\n"
        "  final zwei/Zerstöre().\n"
        "  zwei/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  zwei/FügeDateiHinzu(»qs_wb_dekl_zwei.sss«).\n"
        "  annahme(zwei/Erstellen()).\n"
        "  m3 |= zwei/Module().\n"
        "  annahme(m3/länge == 5).\n"
        "  klein | []*Selbst/Symbol. groß | []*Selbst/Symbol.\n"
        "  lade4 | []*Selbst/Symbol. lade9 | []*Selbst/Symbol.\n"
        "  für m | m3\n"
        "  {\n"
        "    weiche m/art\n"
        "    {\n"
        "      /Modul(symbole) =>\n"
        "      {\n"
        "        wenn m/name == »qs_wb_dekl_param« { klein = symbole. }\n"
        "        wenn m/name == »qs_wb_dekl_param{N=9}« { groß = symbole. }\n"
        "        wenn m/name == »qs_wb_dekl_lade4« { lade4 = symbole. }\n"
        "        wenn m/name == »qs_wb_dekl_lade9« { lade9 = symbole. }\n"
        "      }\n"
        "      sonst => { annahme(unwahr). }\n"
        "    }\n"
        "  }\n"
        "  annahme(klein/länge == 3 ∧ groß/länge == 3).\n"
        "  annahme(klein[0]/größe == 4 ∧ groß[0]/größe == 9).\n"
        "  für i | 0..3 { annahme(klein[i]/name == groß[i]/name ∧ klein[i] != groß[i]). }\n"
        "  annahme(lade4/länge == 3 ∧ lade9/länge == 3).\n"
        "  annahme(lade4[0]/größe == 4 ∧ lade9[0]/größe == 9).\n"
        "  für i | 0..3 { annahme(lade4[i]/name == lade9[i]/name ∧ lade4[i] != lade9[i]). }\n"
        "  #ausgabe »dekl_ok«\n"
        "  ergo 0.\n"
        "}\n";

    // Zugriff auf `*Selbst/Symbol` nach `Zerstöre`: Laufzeitfehler (ohne und mit fremdem Code)
    static const char nach_zerstöre_rein[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= Werkbank/Neu(»tot«).\n"
        "  bank/FügeQuelltextHinzu(»a.sss«; »A || schablone { x | G32. } Ausführen || () -> G32 { ergo 0. }«).\n"
        "  ok |= bank/Erstellen().\n"
        "  annahme(ok).\n"
        "  sym |= bank/Deklarationen()[0].\n"
        "  bank/Zerstöre().\n"
        "  #ausgabe sym/name\n"
        "  ergo 0.\n"
        "}\n";
    static const char nach_zerstöre_fremd[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= Werkbank/Neu(»tot«).\n"
        "  bank/FügeQuelltextHinzu(»a.sss«; »A || schablone { x | G32. } Ausführen || () -> G32 { ergo 0. }«).\n"
        "  ok |= bank/Erstellen().\n"
        "  annahme(ok).\n"
        "  sym |= bank/Deklarationen()[0].\n"
        "  bank/Zerstöre().\n"
        "  AusgabeZeile(»{}«; sym/name).\n"
        "  ergo 0.\n"
        "}\n";

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_mod.sss", modul), "Modul schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_ziel.sss", ziel), "Ziel schreiben");
#define QS_WB_DEKL_HALTER \
    "Halter || schablone { x | [N]N8. }\n" \
    "Lies || (h | *Halter) -> N8 { ergo h/x[0]. }\n" \
    "Gleich || (x | ?T) -> N64 { ergo N. }\n"
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_param.sss", "#parameter (N | N64 = 4).\n" QS_WB_DEKL_HALTER),
        "Modul mit Parameter schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_teil.sss", QS_WB_DEKL_HALTER)
        && qs_wb_schreiben(bs, "e/qs_wb_dekl_lade4.sss", "N || 4.\n#lade \"qs_wb_dekl_teil.sss\".\n")
        && qs_wb_schreiben(bs, "e/qs_wb_dekl_lade9.sss", "N || 9.\n#lade \"qs_wb_dekl_teil.sss\".\n"),
        "Module mit #lade schreiben");
#undef QS_WB_DEKL_HALTER
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_dekl_zwei.sss",
        "A || #import \"qs_wb_dekl_param.sss\".\n"
        "B || #import \"qs_wb_dekl_param.sss\" { /N = 9 }.\n"
        "C || #import \"qs_wb_dekl_lade4.sss\".\n"
        "D || #import \"qs_wb_dekl_lade9.sss\".\n"
        "Ausführen || () -> G32 { a | A/Halter = {}. b | B/Halter = {}. ergo G32(A/Lies(&a) + B/Lies(&b)). }\n"),
        "Ziel mit zwei Ausprägungen schreiben");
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
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_param.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_teil.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_lade4.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_lade9.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_zwei.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_bau.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_dekl_tot.sss"));
    return prüfung_ergebnis_erfolg();
}

// `FügeQuelltextHinzu`, `Einspeisen`, mehrrundige Einspeisung, Namen in Diagnosen, Sperre & 64-Runden-Grenze
Prüfung_Ergebnis
werkbank_prüfer_einspeisen_prüfen(BIS_betriebssystem_t* bs)
{
    // 1. Generator + Ketten-Einspeisung über 2 Runden + Diagnosenamen (benannt und <generiert:N>) + 64-Runden-Grenze
    static const char skript[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/text.sss\".\n"
        "#import \"std/ea.sss\".\n"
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
        "        /IR => { wenn z/modus == 2 { z/bank/Einspeisen(»zu_spät.sss«; »X || 1.«). } }\n"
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
        "            z/bank/Einspeisen(»runde1.sss«; »#marke ende\\nZweiter || schablone { b | G32. }\\n«).\n"
        "          }\n"
        "          wenn m == »ende«\n"
        "          {\n"
        "            z/bank/Einspeisen(»runde2.sss«; »Summe || (a | G32; b | G32) -> G32 { ergo a + b. }\\n«).\n"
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
        "        z/bank/Einspeisen(»«; t/AlsText()).\n"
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
        "  b1 |= Werkbank/Neu(»kette«).\n"
        "  final b1/Zerstöre().\n"
        "  b1/FügeQuelltextHinzu(»start.sss«; »#marke kette\\nErster || schablone { a | G32. }\\n«).\n"
        "  b1/FügeQuelltextHinzu(»haupt.sss«; »Ausführen || () -> G32 { z | Zweiter = { /b = 40 }. ergo Summe(2; z/b). }\\n«).\n"
        "  z1 | Z = { /bank = &b1; /modus = 0 }.\n"
        "  b1/Abonniere(B; &z1).\n"
        "  ok1 |= b1/Erstellen().\n"
        "  annahme(ok1 ∧ z1/lex_gen ∧ z1/dekl_gen).\n"
        "\n"
        "  ## Fall 2: Diagnosen in benanntem und namenlosem (<generiert:1>) Quelltext\n"
        "  b2 |= Werkbank/Neu(»diag«).\n"
        "  final b2/Zerstöre().\n"
        "  b2/FügeQuelltextHinzu(»«; »Ausführen || () -> G32 { x | G32 = \"falsch\". ergo 0. }\\n«).\n"
        "  z2 | Z = { /bank = &b2; /modus = 3 }.\n"
        "  b2/Abonniere(B; &z2).\n"
        "  ok2 |= b2/Erstellen().\n"
        "  annahme(¬ok2).\n"
        "\n"
        "  ## Fall 3: 64-Runden-Grenze\n"
        "  b3 |= Werkbank/Neu(»grenze«).\n"
        "  final b3/Zerstöre().\n"
        "  b3/FügeQuelltextHinzu(»loop.sss«; »S0 || schablone { x | G32. }\\nAusführen || () -> G32 { ergo 0. }\\n«).\n"
        "  z3 | Z = { /bank = &b3; /modus = 1 }.\n"
        "  b3/Abonniere(B; &z3).\n"
        "  ok3 |= b3/Erstellen().\n"
        "  annahme(¬ok3).\n"
        "  AusgabeZeile(»einspeisen_ok«).\n"
        "  ergo 0.\n"
        "}\n";

    static const char zu_spät_skript[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "Z || schablone { bank | *Werkbank. }\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /PhaseBegonnen(a) => { weiche a/phase { /IR => { z/bank/Einspeisen(»x.sss«; »Y || 1.«). } sonst => { } } }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  b |= Werkbank/Neu(»spät«).\n"
        "  final b/Zerstöre().\n"
        "  b/FügeQuelltextHinzu(»a.sss«; »Ausführen || () -> G32 { ergo 0. }«).\n"
        "  z | Z = { /bank = &b }.\n"
        "  b/Abonniere(B; &z).\n"
        "  #ausgabe b/Erstellen()\n"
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

    // Einspeisen nach der Semantik (in /IR) ist ein Laufzeitfehler
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ein_spät.sss", zu_spät_skript), "Zu-spät-Skript schreiben");
    const char* args2[] = { "e/qs_wb_ein_spät.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args2, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Einspeisen nach der Semantik muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "bis zum Ende der Semantik erlaubt") != NULL, "Meldung für zu spätes Einspeisen fehlt");

    // Beispiel d/beispiel_werkbank_generator.sss ebenfalls prüfen
    const char* args3[] = { "d/beispiel_werkbank_generator.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args3, 1, &code, ausgabe), "Generator-Beispiel starten");
    TEST_ANNAHME_GL_G32(0, code, "d/beispiel_werkbank_generator.sss muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "\"name\": \"Ada\"") != NULL, "JSON-Ausgabe des Generators fehlt");

    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_ein_bau.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_ein_spät.sss"));
    return prüfung_ergebnis_erfolg();
}

// Wandelt einen C-Makronamen `AST_KNOTEN_*` in den erwarteten SSS-Variantennamen in `variante Knotenart` um
static void
qs_wb_c_knotenart_zu_sss_name(const char* c_name, char* ziel, size_t ziel_größe)
{
    if (strcmp(c_name, "AST_KNOTEN_ANWEISUNG_RES") == 0)
    {
        snprintf(ziel, ziel_größe, "AnweisungErgo");
        return;
    }
    if (strcmp(c_name, "AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG") == 0)
    {
        snprintf(ziel, ziel_größe, "AnweisungMitUmgebung");
        return;
    }
    const char* p = c_name;
    if (strncmp(p, "AST_KNOTEN_", 11) == 0)
    {
        p += 11;
    }
    size_t out = 0;
    w32 groß = true;
    while (*p != '\0' && out + 3 < ziel_größe)
    {
        unsigned char ch = (unsigned char)*p;
        if (ch == '_')
        {
            groß = true;
            p += 1;
            continue;
        }
        // UTF-8 Umlaute Ä/Ö/Ü (0xC3 0x84/0x96/0x9C) -> ä/ö/ü (0xC3 0xA4/0xB6/0xBC)
        if (ch == 0xC3 && p[1] != '\0')
        {
            unsigned char b2 = (unsigned char)p[1];
            ziel[out++] = (char)ch;
            if (!groß && (b2 == 0x84 || b2 == 0x96 || b2 == 0x9C))
            {
                ziel[out++] = (char)(b2 + 0x20);
            }
            else if (groß && (b2 == 0xA4 || b2 == 0xB6 || b2 == 0xBC))
            {
                ziel[out++] = (char)(b2 - 0x20);
            }
            else
            {
                ziel[out++] = (char)b2;
            }
            groß = false;
            p += 2;
            continue;
        }
        ziel[out++] = groß ? (char)toupper(ch) : (char)tolower(ch);
        groß = false;
        p += 1;
    }
    ziel[out] = '\0';
}

// Spiegeltest Knotenart (sss-ew0.3): prüft 1:1-Übereinstimmung zwischen `Syn_Knoten_Art` (q/spf/asb.h),
// `syn_knotenart_nummer` (q/spf/asb_kinder.c) sowie `Knotenart` und `WerkbankKnotenart` (d/std/ersteller.sss)
Prüfung_Ergebnis
werkbank_prüfer_knotenart_spiegel_prüfen(BIS_betriebssystem_t* bs)
{
    static const struct
    {
        AST_knoten_art_e wert;
        const char* c_name;
    } c_arten[] = {
#define X(N, W, ...) { N, #N },
        Syn_Knoten_Art
#undef X
    };
    g32 c_anzahl = (g32)(sizeof(c_arten) / sizeof(c_arten[0]));

    // 1. Jeder C-Enum-Wert ist eindeutig und bildet bijektiv auf 0..c_anzahl-1 ab
    for (g32 i = 0; i < c_anzahl; ++i)
    {
        TEST_ANNAHME_GL_G32(i, syn_knotenart_nummer(c_arten[i].wert),
            "syn_knotenart_nummer weicht vom Index in Syn_Knoten_Art ab");
        for (g32 j = i + 1; j < c_anzahl; ++j)
        {
            TEST_ANNAHME(c_arten[i].wert != c_arten[j].wert,
                "Doppelter Enum-Wert in Syn_Knoten_Art");
        }
    }

    // 2. d/std/ersteller.sss parsen und `Knotenart` + `WerkbankKnotenart` prüfen
    BIS_speicher_t ps = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t schöpfer = spf_schöpfer(&ps, &fs, *bs);
    BIS_datei_t datei = {0};
    TEST_ANNAHME(bis_speicher_datei_einlesen(&ps, bs, bis_text("d/std/ersteller.sss"), &datei),
        "d/std/ersteller.sss einlesen");

    SPF_lexer_t* lexer = spf_lexer(&ps, bis_text("d/std/ersteller.sss"), datei.inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(&schöpfer, bis_text("d/std/ersteller.sss"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    TEST_ANNAHME(asb != NULL && !spf_diagnostik_hat_fehler(syntax->diagnostik),
        "d/std/ersteller.sss muss fehlerfrei parsen");

    SYN_knoten_t* knotenart_var = NULL;
    SYN_knoten_t* knotenart_fn = NULL;
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION) continue;
        SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
        if (dekl == NULL || bis_feld_anzahl(dekl->deklaration->namen) == 0) continue;
        SYN_knoten_t* nk = bis_feld_zgr_element(dekl->deklaration->namen, 0);
        if (nk == NULL || nk->ausdruck == NULL) continue;
        BIS_text_t name = SynAusdr_Bez(nk).wert;
        if (dekl->art == AST_KNOTEN_DEKLARATION_VARIANTE && bis_text_ist_gleich(name, bis_text("Knotenart")))
        {
            knotenart_var = dekl->deklaration->variante.ausdruck;
        }
        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE && bis_text_ist_gleich(name, bis_text("WerkbankKnotenart")))
        {
            knotenart_fn = dekl->deklaration->routine.ausdruck;
        }
    }

    TEST_ANNAHME(knotenart_var != NULL && knotenart_var->art == AST_KNOTEN_AUSDRUCK_VARIANTE,
        "variante Knotenart in d/std/ersteller.sss fehlt");
    TEST_ANNAHME(knotenart_fn != NULL && knotenart_fn->art == AST_KNOTEN_AUSDRUCK_ROUTINE,
        "WerkbankKnotenart in d/std/ersteller.sss fehlt");

    BIS_Feld(SYN_variante_eintrag_t*) einträge = knotenart_var->ausdruck->variante.einträge;
    TEST_ANNAHME_GL_G32(c_anzahl, bis_feld_anzahl(einträge),
        "Anzahl der Einträge in variante Knotenart muss exakt Syn_Knoten_Art entsprechen");

    for (g32 i = 0; i < c_anzahl; ++i)
    {
        SYN_variante_eintrag_t* ve = bis_feld_zgr_element(einträge, i);
        char erwartet[128];
        qs_wb_c_knotenart_zu_sss_name(c_arten[i].c_name, erwartet, sizeof(erwartet));
        TEST_ANNAHME(ve != NULL && bis_text_ist_gleich(ve->name, bis_text(erwartet)),
            "Variantenname in Knotenart weicht von Syn_Knoten_Art ab");
    }

    // 3. `WerkbankKnotenart`: `weiche zahl` deckt jeden Tag 0..c_anzahl-1 exakt auf dieselbe Variante ab
    SYN_knoten_t* rumpf = knotenart_fn->ausdruck->routine.rumpf;
    TEST_ANNAHME(rumpf != NULL && rumpf->art == AST_KNOTEN_ANWEISUNG_BLOCK &&
        bis_feld_anzahl(rumpf->anweisung->block.anweisungen) >= 1,
        "Rumpf von WerkbankKnotenart fehlt");
    SYN_knoten_t* ergo_anw = bis_feld_zgr_element(rumpf->anweisung->block.anweisungen, 0);
    TEST_ANNAHME(ergo_anw != NULL && ergo_anw->art == AST_KNOTEN_ANWEISUNG_RES &&
        ergo_anw->anweisung->res.ausdruck != NULL &&
        ergo_anw->anweisung->res.ausdruck->art == AST_KNOTEN_AUSDRUCK_WEICHE,
        "weiche in WerkbankKnotenart fehlt");
    BIS_Feld(SYN_muster_t*) arme = ergo_anw->anweisung->res.ausdruck->ausdruck->weiche.muster;
    TEST_ANNAHME(bis_feld_anzahl(arme) == c_anzahl + 1,
        "WerkbankKnotenart muss für jede Knotenart einen weiche-Arm plus sonst besitzen");
    for (g32 i = 0; i < c_anzahl; ++i)
    {
        SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
        SYN_variante_eintrag_t* ve = bis_feld_zgr_element(einträge, i);
        TEST_ANNAHME(arm != NULL && arm->muster != NULL && arm->muster->art == SYN_MUSTER_LITERAL &&
            arm->muster->literal.ausdruck != NULL &&
            arm->muster->literal.ausdruck->art == AST_KNOTEN_AUSDRUCK_GANZZAHL &&
            arm->muster->literal.ausdruck->ausdruck->ganzzahl.wert == i,
            "weiche-Arm-Zahl in WerkbankKnotenart stimmt nicht mit dem Tag überein");
        TEST_ANNAHME(arm->anweisung != NULL && arm->anweisung->art == AST_KNOTEN_ANWEISUNG_AUSDRUCK &&
            arm->anweisung->anweisung->ausdruck.ausdruck != NULL &&
            arm->anweisung->anweisung->ausdruck.ausdruck->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ &&
            bis_text_ist_gleich(arm->anweisung->anweisung->ausdruck.ausdruck->ausdruck->variante_kurz.name, ve->name),
            "weiche-Arm-Ergebnis in WerkbankKnotenart passt nicht zu variante Knotenart");
    }

    bis_speicher_arena_zerstören(&fs);
    bis_speicher_arena_zerstören(&ps);
    return prüfung_ergebnis_erfolg();
}

// Syntaxbaum lesen, ändern (Ersetze, FügeDavorEin, FügeDanachEin, Entferne, Verschiebe),
// Typ()/Bezug() nach Semantik, Fehlerdiagnosen & Laufzeitfehler (sss-ew0.3)
Prüfung_Ergebnis
werkbank_prüfer_syntaxbaum_prüfen(BIS_betriebssystem_t* bs)
{
    static const char modul[] =
        "Helfer || (n | G32) -> G32 { ergo n + 1. }\n";
    static const char haupt_skript[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "\n"
        "Z || schablone\n"
        "{\n"
        "  bank          | *Werkbank.\n"
        "  diag_anzahl   | G32.\n"
        "  gemerkt_aufruf | Option[Knotenkennung].\n"
        "  gemerkt_add    | Option[Knotenkennung].\n"
        "  gemerkt_mod    | Option[Knotenkennung].\n"
        "  nach_sem_ok    | Bool.\n"
        "  umbau_ok       | Bool.\n"
        "}\n"
        "\n"
        "FindeRoutineBlock || (wurzel | Knotenkennung; gesucht | Text) -> Option[Knotenkennung]\n"
        "{\n"
        "  für k | wurzel/Kinder()\n"
        "  {\n"
        "    weiche k/Art()\n"
        "    {\n"
        "      /AnweisungDeklaration =>\n"
        "      {\n"
        "        wenn k/Name() == gesucht\n"
        "        {\n"
        "          d |= k/Kinder()[0].\n"
        "          für dk | d/Kinder()\n"
        "          {\n"
        "            weiche dk/Art()\n"
        "            {\n"
        "              /AusdruckRoutine =>\n"
        "              {\n"
        "                für rk | dk/Kinder()\n"
        "                {\n"
        "                  weiche rk/Art()\n"
        "                  {\n"
        "                    /AnweisungBlock => { ergo /Etwas(rk). }\n"
        "                    sonst => { }\n"
        "                  }\n"
        "                }\n"
        "              }\n"
        "              sonst => { }\n"
        "            }\n"
        "          }\n"
        "        }\n"
        "      }\n"
        "      sonst => { }\n"
        "    }\n"
        "  }\n"
        "  ergo /Nichts.\n"
        "}\n"
        "\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /Diagnose(m) =>\n"
        "    {\n"
        "      z/diag_anzahl += 1.\n"
        "      ergo /Verbraucht.\n"
        "    }\n"
        "    /PhaseBeendet(a) =>\n"
        "    {\n"
        "      weiche a/phase\n"
        "      {\n"
        "        /Parsen =>\n"
        "        {\n"
        "          wenn a/datei == »ziel.sss«\n"
        "          {\n"
        "            weiche z/bank/Wurzelknoten(»gibt_es_nicht.sss«) { /Nichts => { } /Etwas(*) => { annahme(unwahr). } }\n"
        "            w | Knotenkennung = {}.\n"
        "            weiche z/bank/Wurzelknoten(a/datei) { /Etwas(x) => { w = x. } /Nichts => { annahme(unwahr). } }\n"
        "            weiche z/bank/Wurzelknoten(»«) { /Etwas(x) => { annahme(x == w). } /Nichts => { annahme(unwahr). } }\n"
        "            weiche w/Art() { /Datei => { } sonst => { annahme(unwahr). } }\n"
        "            weiche w/Eltern() { /Nichts => { } /Etwas(*) => { annahme(unwahr). } }\n"
        "            w_name |= w/Name().\n"
        "            w_text |= w/Text().\n"
        "            annahme(w_name == »ziel.sss« ∧ w_text/länge > 0).\n"
        "            wsp |= w/Spanne().\n"
        "            annahme(wsp/datei == »ziel.sss« ∧ wsp/zeile == 1 ∧ wsp/anfang == 0 ∧ wsp/ende > 0).\n"
        "\n"
        "            ## Eltern/Kinder prüfen + vor Semantik sind Typ() und Bezug() /Nichts\n"
        "            wk |= w/Kinder().\n"
        "            annahme(wk/länge >= 3).\n"
        "            weiche wk[0]/Eltern() { /Etwas(p) => { annahme(p == w). } /Nichts => { annahme(unwahr). } }\n"
        "            weiche wk[0]/Typ() { /Nichts => { } /Etwas(*) => { annahme(unwahr). } }\n"
        "            weiche wk[0]/Bezug() { /Nichts => { } /Etwas(*) => { annahme(unwahr). } }\n"
        "\n"
        "            ## 1. In `Rechne`: Literal 10 -> 40 per Ersetze + vor Semantik Binärausdruck merken\n"
        "            rblock | Knotenkennung = {}.\n"
        "            weiche FindeRoutineBlock(w; »Rechne«) { /Etwas(b) => { rblock = b. } /Nichts => { annahme(unwahr). } }\n"
        "            ergo_anw |= rblock/Kinder()[0].\n"
        "            weiche ergo_anw/Art() { /AnweisungErgo => { } sonst => { annahme(unwahr). } }\n"
        "            add |= ergo_anw/Kinder()[0].\n"
        "            weiche add/Art() { /AusdruckBinär => { } sonst => { annahme(unwahr). } }\n"
        "            annahme(add/Zeichen() == »+« ∧ ergo_anw/Zeichen() == »« ∧ w/Zeichen() == »«).\n"
        "            z/gemerkt_add = /Etwas(add).\n"
        "            links |= add/Kinder()[0].\n"
        "            rechts |= add/Kinder()[1].\n"
        "            r_text0 |= rechts/Text().\n"
        "            annahme(r_text0 == »10«).\n"
        "            r_sp |= rechts/Spanne().\n"
        "            annahme(r_sp/zeile >= 1 ∧ r_sp/spalte >= 1).\n"
        "            ok_e1 |= rechts/Ersetze(»40«).\n"
        "            annahme(ok_e1).\n"
        "            r_text1 |= rechts/Text().\n"
        "            annahme(r_text1 == »40«).\n"
        "            weiche rechts/Art() { /AusdruckGanzzahl => { } sonst => { annahme(unwahr). } }\n"
        "\n"
        "            ## Fehlerfälle (Diagnose + unwahr, Baum bleibt heil)\n"
        "            vor_diag |= z/diag_anzahl.\n"
        "            ok_f1 |= rechts/Ersetze(»??? kaputt«).\n"
        "            annahme(¬ok_f1).\n"
        "            annahme(z/diag_anzahl > vor_diag).\n"
        "            r_text2 |= rechts/Text().\n"
        "            annahme(r_text2 == »40«).\n"
        "            vor_diag = z/diag_anzahl.\n"
        "            ok_f2 |= links/FügeDavorEin(»1«).\n"
        "            annahme(¬ok_f2).\n"
        "            annahme(z/diag_anzahl > vor_diag).\n"
        "            vor_diag = z/diag_anzahl.\n"
        "            ok_f3 |= w/Entferne().\n"
        "            annahme(¬ok_f3).\n"
        "            annahme(z/diag_anzahl > vor_diag).\n"
        "            vor_diag = z/diag_anzahl.\n"
        "            ok_f4 |= rblock/Verschiebe(ergo_anw).\n"
        "            annahme(¬ok_f4).\n"
        "            annahme(z/diag_anzahl > vor_diag).\n"
        "\n"
        "            ## 2. In `Ausführen`: FügeDavorEin, FügeDanachEin, Entferne (Anweisung + sonst-Zweig), Verschiebe\n"
        "            ablock | Knotenkennung = {}.\n"
        "            weiche FindeRoutineBlock(w; »Ausführen«) { /Etwas(b) => { ablock = b. } /Nichts => { annahme(unwahr). } }\n"
        "            ## Ausgangslage in Ausführen:\n"
        "            ## [0] x | G32 = 1.\n"
        "            ## [1] x = x + 2.\n"
        "            ## [2] x = x * 3.\n"
        "            ## [3] x = x + 999.   (wird entfernt)\n"
        "            ## [4] wenn unwahr { x = 0. } sonst { x = x + 500. } (sonst wird entfernt)\n"
        "            ## [5] r |= Rechne(x) + Mod/Helfer(0).\n"
        "            ## [6] ergo r.\n"
        "            ak |= ablock/Kinder().\n"
        "            annahme(ak/länge == 7).\n"
        "            annahme(ak[1]/Zeichen() == »=« ∧ ak[2]/Kinder()[1]/Zeichen() == »*«).\n"
        "            ## [3] entfernen\n"
        "            ok_entf1 |= ak[3]/Entferne().\n"
        "            annahme(ok_entf1).\n"
        "            ## [4] (jetzt Index 3): sonst-Zweig entfernen\n"
        "            wenn_k |= ablock/Kinder()[3].\n"
        "            weiche wenn_k/Art() { /AnweisungWenn => { } sonst => { annahme(unwahr). } }\n"
        "            wk_vor |= wenn_k/Kinder().\n"
        "            annahme(wk_vor/länge == 3).\n"
        "            ok_entf2 |= wk_vor[2]/Entferne().\n"
        "            annahme(ok_entf2).\n"
        "            wk_nach |= wenn_k/Kinder().\n"
        "            annahme(wk_nach/länge == 2).\n"
        "            ## [2] (`x = x * 3.`) vor [1] (`x = x + 2.`) verschieben: (1*3)+2 = 5 statt (1+2)*3 = 9!\n"
        "            ak2 |= ablock/Kinder().\n"
        "            ok_vers |= ak2[2]/Verschiebe(ak2[1]).\n"
        "            annahme(ok_vers).\n"
        "            ## FügeDavorEin vor [0] und FügeDanachEin nach `x = x + 2.` (jetzt Index 3 nach Einfügen)\n"
        "            ok_davor |= ablock/Kinder()[0]/FügeDavorEin(»bonus | G32 = 1.«).\n"
        "            annahme(ok_davor).\n"
        "            ok_danach |= ablock/Kinder()[3]/FügeDanachEin(»x = x + bonus.«).\n"
        "            annahme(ok_danach).\n"
        "            ## Also: bonus=1, x=1 -> x=1*3=3 -> x=3+2=5 -> x=5+1=6; Rechne(6)=6+40=46; Mod/Helfer(0)=1 -> 47!\n"
        "\n"
        "            ## Aufruf `Rechne(x)` und Modul-Bezeichner `Mod` vor der Semantik merken\n"
        "            ## In `r |= Rechne(x) + Mod/Helfer(0).`: AnweisungDeklaration -> DeklarationVariable -> Kinder: [Bezeichner(r), Binär]\n"
        "            r_dekl_anw |= ablock/Kinder()[6].\n"
        "            r_dekl |= r_dekl_anw/Kinder()[0].\n"
        "            r_bin |= r_dekl/Kinder()[1].\n"
        "            z/gemerkt_aufruf = /Etwas(r_bin/Kinder()[0]).\n"
        "            mod_aufruf |= r_bin/Kinder()[1].\n"
        "            mod_eig |= mod_aufruf/Kinder()[0].\n"
        "            z/gemerkt_mod = /Etwas(mod_eig/Kinder()[0]).\n"
        "            z/umbau_ok = wahr.\n"
        "          }\n"
        "        }\n"
        "        /Semantik =>\n"
        "        {\n"
        "          wenn a/datei != »ziel.sss« { ergo /Weiter. }\n"
        "          ## Ändern nach Beginn der Semantik muss unwahr liefern + Diagnose melden\n"
        "          weiche z/gemerkt_add\n"
        "          {\n"
        "            /Etwas(add) =>\n"
        "            {\n"
        "              vor |= z/diag_anzahl.\n"
        "              ok_spät |= add/Ersetze(»1«).\n"
        "              annahme(¬ok_spät).\n"
        "              annahme(z/diag_anzahl > vor).\n"
        "              annahme(add/Zeichen() == »+«).\n"
        "              ## Typ() nach der Semantik auf vor Semantik gemerkter Kennung!\n"
        "              weiche add/Typ()\n"
        "              {\n"
        "                /Etwas(t) => { annahme(t/name == »G32«). }\n"
        "                /Nichts => { annahme(unwahr). }\n"
        "              }\n"
        "            }\n"
        "            /Nichts => { annahme(unwahr). }\n"
        "          }\n"
        "          ## Bezug() auf Aufruf == identischer `*Selbst/Symbol`-Zeiger wie in Deklarationen()\n"
        "          weiche z/gemerkt_aufruf\n"
        "          {\n"
        "            /Etwas(auf) =>\n"
        "            {\n"
        "              weiche auf/Typ() { /Etwas(t) => { annahme(t/name == »G32«). } /Nichts => { annahme(unwahr). } }\n"
        "              weiche auf/Bezug()\n"
        "              {\n"
        "                /Etwas(b) =>\n"
        "                {\n"
        "                  annahme(b/name == »Rechne«).\n"
        "                  gef | Bool = unwahr.\n"
        "                  für d | z/bank/Deklarationen() { wenn d == b { gef = wahr. } }\n"
        "                  annahme(gef).\n"
        "                }\n"
        "                /Nichts => { annahme(unwahr). }\n"
        "              }\n"
        "            }\n"
        "            /Nichts => { annahme(unwahr). }\n"
        "          }\n"
        "          ## Bezug() auf Modul == identischer `*Selbst/Symbol`-Zeiger wie in Module()\n"
        "          weiche z/gemerkt_mod\n"
        "          {\n"
        "            /Etwas(mk) =>\n"
        "            {\n"
        "              weiche mk/Bezug()\n"
        "              {\n"
        "                /Etwas(b) =>\n"
        "                {\n"
        "                  gef | Bool = unwahr.\n"
        "                  für m | z/bank/Module() { wenn m == b { gef = wahr. } }\n"
        "                  annahme(gef).\n"
        "                }\n"
        "                /Nichts => { annahme(unwahr). }\n"
        "              }\n"
        "            }\n"
        "            /Nichts => { annahme(unwahr). }\n"
        "          }\n"
        "          z/nach_sem_ok = wahr.\n"
        "        }\n"
        "        sonst => { }\n"
        "      }\n"
        "    }\n"
        "    /Fertig(f) =>\n"
        "    {\n"
        "      annahme(f/erfolg ∧ f/hat_rückgabe ∧ f/rückgabe == 47).\n"
        "    }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  ziel |= »Mod || #import \"qs_wb_asb_mod.sss\".\n"
        "Rechne || (a | G32) -> G32 { ergo a + 10. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  x | G32 = 1.\n"
        "  x = x + 2.\n"
        "  x = x * 3.\n"
        "  x = x + 999.\n"
        "  wenn unwahr { x = 0. } sonst { x = x + 500. }\n"
        "  r |= Rechne(x) + Mod/Helfer(0).\n"
        "  ergo r.\n"
        "}\n"
        "«.\n"
        "  bank |= Werkbank/Neu(»asb«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/FügeQuelltextHinzu(»ziel.sss«; ziel).\n"
        "  z | Z = { /bank = &bank; /gemerkt_aufruf = /Nichts; /gemerkt_add = /Nichts; /gemerkt_mod = /Nichts }.\n"
        "  bank/Abonniere(B; &z).\n"
        "  ok_bau1 |= bank/Erstellen().\n"
        "  annahme(ok_bau1).\n"
        "  annahme(z/umbau_ok ∧ z/nach_sem_ok).\n"
        "\n"
        "  ## Nach Baue() lesend bis Zerstöre (auch ohne Abonnent), Ändern liefert unwahr\n"
        "  weiche bank/Wurzelknoten(»ziel.sss«)\n"
        "  {\n"
        "    /Etwas(w) =>\n"
        "    {\n"
        "      wk_ende |= w/Kinder().\n"
        "      annahme(wk_ende/länge >= 3).\n"
        "      ok_ende |= wk_ende[0]/Ersetze(»Y || 1.«).\n"
        "      annahme(¬ok_ende).\n"
        "    }\n"
        "    /Nichts => { annahme(unwahr). }\n"
        "  }\n"
        "  ohne |= Werkbank/Neu(»ohne«).\n"
        "  final ohne/Zerstöre().\n"
        "  ohne/FügeQuelltextHinzu(»kurz.sss«; »Rechne || (a | G32) -> G32 { ergo a + 6. }\nAusführen || () -> G32 { ergo Rechne(5). }«).\n"
        "  ok_bau2 |= ohne/Erstellen().\n"
        "  annahme(ok_bau2).\n"
        "  weiche ohne/Wurzelknoten(»kurz.sss«)\n"
        "  {\n"
        "    /Etwas(w2) =>\n"
        "    {\n"
        "      weiche FindeRoutineBlock(w2; »Rechne«)\n"
        "      {\n"
        "        /Etwas(b2) =>\n"
        "        {\n"
        "          bin2 |= b2/Kinder()[0]/Kinder()[0].\n"
        "          weiche bin2/Typ() { /Etwas(t) => { annahme(t/name == »G32«). } /Nichts => { annahme(unwahr). } }\n"
        "        }\n"
        "        /Nichts => { annahme(unwahr). }\n"
        "      }\n"
        "    }\n"
        "    /Nichts => { annahme(unwahr). }\n"
        "  }\n"
        "  AusgabeZeile(»asb_ok«).\n"
        "  ergo 0.\n"
        "}\n";

    static const char entfernt_skript[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "Z || schablone { bank | *Werkbank. }\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /PhaseBeendet(a) =>\n"
        "    {\n"
        "      weiche a/phase\n"
        "      {\n"
        "        /Parsen =>\n"
        "        {\n"
        "          weiche z/bank/Wurzelknoten(a/datei)\n"
        "          {\n"
        "            /Etwas(w) =>\n"
        "            {\n"
        "              k |= w/Kinder()[0].\n"
        "              annahme(k/Entferne()).\n"
        "              #ausgabe k/Art()\n"
        "            }\n"
        "            /Nichts => { }\n"
        "          }\n"
        "        }\n"
        "        sonst => { }\n"
        "      }\n"
        "    }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  b |= Werkbank/Neu(»entf«).\n"
        "  final b/Zerstöre().\n"
        "  b/FügeQuelltextHinzu(»a.sss«; »X || 1.\nAusführen || () -> G32 { ergo 0. }«).\n"
        "  z | Z = { /bank = &b }.\n"
        "  b/Abonniere(B; &z).\n"
        "  #ausgabe b/Erstellen()\n"
        "  ergo 0.\n"
        "}\n";

    static const char kind_entfernt_skript[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "Z || schablone { bank | *Werkbank. }\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /PhaseBeendet(a) =>\n"
        "    {\n"
        "      weiche a/phase\n"
        "      {\n"
        "        /Parsen =>\n"
        "        {\n"
        "          weiche z/bank/Wurzelknoten(a/datei)\n"
        "          {\n"
        "            /Etwas(w) =>\n"
        "            {\n"
        "              k |= w/Kinder()[0].\n"
        "              kind |= k/Kinder()[0].\n"
        "              annahme(k/Entferne()).\n"
        "              #ausgabe kind/Text()\n"
        "            }\n"
        "            /Nichts => { }\n"
        "          }\n"
        "        }\n"
        "        sonst => { }\n"
        "      }\n"
        "    }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  b |= Werkbank/Neu(»kentf«).\n"
        "  final b/Zerstöre().\n"
        "  b/FügeQuelltextHinzu(»a.sss«; »X || 1.\nAusführen || () -> G32 { ergo 0. }«).\n"
        "  z | Z = { /bank = &b }.\n"
        "  b/Abonniere(B; &z).\n"
        "  #ausgabe b/Erstellen()\n"
        "  ergo 0.\n"
        "}\n";

    static const char nach_zerstöre_skript[] =
        "#import \"std/ersteller.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  b |= Werkbank/Neu(»tot_asb«).\n"
        "  b/FügeQuelltextHinzu(»a.sss«; »Ausführen || () -> G32 { ergo 0. }«).\n"
        "  annahme(b/Erstellen()).\n"
        "  w | Knotenkennung = {}.\n"
        "  weiche b/Wurzelknoten(»a.sss«) { /Etwas(x) => { w = x. } /Nichts => { annahme(unwahr). } }\n"
        "  b/Zerstöre().\n"
        "  #ausgabe w/Art()\n"
        "  ergo 0.\n"
        "}\n";

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_asb_mod.sss", modul), "ASB-Modul schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_asb_bau.sss", haupt_skript), "ASB-Prüfskript schreiben");

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    const char* args1[] = { "e/qs_wb_asb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args1, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "ASB-Prüfskript muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "asb_ok") != NULL, "Abschlussmarke asb_ok fehlt");

    // Zugriff auf entfernte Knotenkennung -> Laufzeitfehler
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_asb_err.sss", entfernt_skript), "Entfernt-Skript schreiben");
    const char* args_err[] = { "e/qs_wb_asb_err.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args_err, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Zugriff auf entfernten Knoten muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "entfernten Knoten") != NULL, "Fehlermeldung für entfernten Knoten fehlt");

    // Zugriff auf Nachkommen eines entfernten Knotens -> Laufzeitfehler
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_asb_err.sss", kind_entfernt_skript), "Kind-Entfernt-Skript schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, args_err, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Zugriff auf Nachkommen eines entfernten Knotens muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "entfernten Knoten") != NULL, "Fehlermeldung für entfernten Nachkommen fehlt");

    // Zugriff nach Zerstöre -> Laufzeitfehler
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_asb_err.sss", nach_zerstöre_skript), "Nach-Zerstöre-Skript schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, args_err, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Zugriff auf Knotenkennung nach Zerstöre muss Laufzeitfehler sein");
    TEST_ANNAHME(strstr(ausgabe, "gibt es nicht (mehr)") != NULL, "Fehlermeldung nach Zerstöre fehlt");

    // Beispiel d/beispiel_werkbank_umbau.sss prüfen
    const char* args_bsp[] = { "d/beispiel_werkbank_umbau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args_bsp, 1, &code, ausgabe), "Umbau-Beispiel starten");
    TEST_ANNAHME_GL_G32(0, code, "d/beispiel_werkbank_umbau.sss muss durchlaufen");
    TEST_ANNAHME(strstr(ausgabe, "[Protokoll #1] betrete Hinweis") != NULL, "Protokolleintrag Hinweis fehlt");
    TEST_ANNAHME(strstr(ausgabe, "[Protokoll #2] betrete Verdopple") != NULL, "Protokolleintrag Verdopple fehlt");
    TEST_ANNAHME(strstr(ausgabe, "[Protokoll #3] betrete Skaliere") != NULL, "Protokolleintrag Skaliere fehlt");
    TEST_ANNAHME(strstr(ausgabe, "Ergebnis: 42 (Protokolleinträge: 3)") != NULL, "Ausgabe des Umbau-Beispiels fehlt");

    // `Code()` eines Knotens samt `#lokal`, auch nach Zerstöre (sss-4qj.4)
    static const char code_skript[] =
        "#import \"std/ersteller.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "Bau || () -> G32\n"
        "{\n"
        "  bank |= Werkbank/Neu(\"code\").\n"
        "  bank/FügeQuelltextHinzu(\"ziel.sss\"; \"##* gut\\n#lokal Vier || () -> G32 { ergo 4. }\\nAusführen || () -> G32 { x | G32 = 3. ergo x + Vier(). }\").\n"
        "  ok |= bank/Erstellen(). annahme(ok).\n"
        "  c | Code = #code { }.\n"
        "  weiche bank/Wurzelknoten(\"ziel.sss\")\n"
        "  {\n"
        "    /Etwas(w) =>\n"
        "    {\n"
        "      k |= w/Kinder().\n"
        "      annahme(k[0]/Code()/Knoten()/Text() == \"#lokal Vier || () -> G32 { ergo 4. }\\n\").\n"
        "      annahme(w/Code()/Knoten()/Kinder()/länge == k/länge).\n"
        "      c = k[1]/Code().\n"
        "    }\n"
        "    /Nichts => { annahme(unwahr). }\n"
        "  }\n"
        "  bank/Zerstöre().\n"
        "  annahme(c/Knoten()/Kinder()[0]/Name() == \"Ausführen\").\n"
        "  ergo 7.\n"
        "}\n"
        "Ausführen || () { AusgabeZeile(\"{}\"; #! Bau()). }\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_asb_bau.sss", code_skript), "Code-Skript schreiben");
    const char* args_code[] = { "e/qs_wb_asb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, args_code, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code == 0 && strstr(ausgabe, "7") != NULL, "Code() an Werkbank-Knoten");

    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_asb_mod.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_asb_bau.sss"));
    bis_bs_datei_löschen(bs, bis_text("e/qs_wb_asb_err.sss"));
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
werkbank_prüfer_programmparameter_prüfen(BIS_betriebssystem_t* bs)
{
    static const char modul[] =
        "Stufe || variante { Still. Laut. }\n"
        "#programmparameter (WERT | G32 = 1; STUFE | Stufe = /Still).\n";
    static const char ziel[] =
        "M || #import »qs_wb_pp_modul.sss« { /WERT = 2 }.\n"
        "Ausführen || () -> G32 { #ausgabe M/WERT #ausgabe M/STUFE ergo M/WERT. }\n";
    static const char programm[] = QS_WB_KOPF
        "Bauen || (name | Text; eingabe | Text) -> Bool\n"
        "{\n"
        "  bank |= Werkbank/Neu(»pp«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/einstellungen/arbeitsverzeichnis = »e«.\n"
        "  bank/FügeDateiHinzu(»qs_wb_pp_ziel.sss«).\n"
        "  wenn eingabe/länge > 0 { bank/SetzeProgrammparameter(»qs_wb_pp_modul.sss«; name; eingabe). }\n"
        "  ergo bank/Erstellen().\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  #ausgabe Bauen(»«; »«)\n"
        "  #ausgabe Bauen(»WERT«; »40 + 2«)\n"
        "  #ausgabe Bauen(»STUFE«; »/Laut«)\n"
        "  #ausgabe Bauen(»WERTE«; »1«)\n"
        "  ergo 0.\n"
        "}\n";
    static const char gesperrt[] = QS_WB_KOPF
        "C || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  z/bank/SetzeProgrammparameter(»qs_wb_pp_modul.sss«; »WERT«; »3«).\n"
        "  weiche e { sonst => { } }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= Werkbank/Neu(»pp«).\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_pp_ziel.sss«).\n"
        "  z | Z = {}.\n"
        "  z/bank = bank.\n"
        "  bank/Abonniere(C; &z).\n"
        "  #ausgabe bank/Erstellen()\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_pp_modul.sss", modul), "Modul schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_pp_ziel.sss", ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", programm), "Bauskript schreiben");

    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    const char* lauf[] = { "e/qs_wb_bau.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, lauf, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Das Bauskript muss durchlaufen");
    const char* erwartet[] = { "\n2", "/Still", "wahr", "\n42", "/Still", "wahr", "\n2", "/Laut", "wahr", "unwahr" };
    const char* rest = ausgabe;
    for (g32 i = 0; i < (g32)(sizeof(erwartet) / sizeof(erwartet[0])); ++i)
    {
        rest = strstr(rest, erwartet[i]);
        TEST_ANNAHME(rest != NULL, "Werkbank: Wert fehlt oder steht an falscher Stelle");
        rest += strlen(erwartet[i]);
    }
    TEST_ANNAHME(strstr(ausgabe, "hat keinen Programmparameter »WERTE«; es gibt: WERT, STUFE") != NULL,
        "Unbekannter Name muss gemeldet werden");

    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_bau.sss", gesperrt), "Sperrfall schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, lauf, 1, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0 && strstr(ausgabe, "ist die Werkbank gesperrt") != NULL, "Setzen während »Baue« ist ein Fehler");

    // Kommandozeile: mehrere Schalter, beide Schreibweisen, Vorrang vor dem Hauptprogramm
    const char* zeile[] = { "--programmparameter", "qs_wb_pp_modul.sss:WERT=5",
        "--programmparameter=qs_wb_pp_modul.sss:STUFE=/Laut", "e/qs_wb_pp_ziel.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, zeile, 4, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(strstr(ausgabe, "\n5") != NULL && strstr(ausgabe, "/Laut") != NULL, "Werte der Kommandozeile fehlen");
    // Der Pfad darf auch vom Arbeitsverzeichnis aus gelten
    const char* pfad[] = { "--programmparameter", "e/qs_wb_pp_modul.sss:WERT=6", "e/qs_wb_pp_ziel.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, pfad, 3, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(strstr(ausgabe, "\n6") != NULL, "Pfad vom Arbeitsverzeichnis aus");

    static const struct
    {
        const char* angabe;
        const char* text;
    } fehler[] = {
        { "qs_wb_pp_modul.sss", "erwartet Datei:Name=Wert" },
        { "qs_wb_pp_modul.sss:WERTE=1", "es gibt: WERT, STUFE" },
        { "qs_wb_pp_modul.sss:WERT=wahr", "E0016" },
        { "qs_wb_ziel.sss:WERT=1", "deklariert kein #programmparameter" },
        { "std/json.sss:WERT=1", "std/json.sss" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fehler) / sizeof(fehler[0])); ++i)
    {
        const char* args[] = { "--programmparameter", fehler[i].angabe, "e/qs_wb_pp_ziel.sss" };
        TEST_ANNAHME(qs_wb_lauf(bs, args, 3, &code, ausgabe), "Ersteller starten");
        TEST_ANNAHME(code != 0 && strstr(ausgabe, fehler[i].text) != NULL, (char*)fehler[i].angabe);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
werkbank_prüfer_rumpf_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_rumpf_teil.sss", "Teil || () -> G32 { ergo 7. }\n"), "Teil schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_rumpf_ziel.sss",
        "#lade \"qs_wb_rumpf_teil.sss\".\n"
        "Zähler | G32 = 3.\n"
        "Grüße || (name | Text) -> G32 { n |= 3. ergo n. }\n"
        "Punkt || schablone { x | G32. }\n"
        "Zeigbar || vertrag { Zeige || (*ego). Vorgabe || (*ego) -> G32 { ergo 5. } }\n"
        "impl Punkt { Doppelt || (*ego) -> G32 { ergo ego/x * 2. } }\n"
        "impl Zeigbar für Punkt { Zeige || (*ego) { } }\n"
        "Größer || (a, b | ?T) -> T { wenn a > b { ergo a. } ergo b. }\n"
        "#einfügen \"Erzeugt || () -> G32 { ergo 1. }\".\n"
        "Ausführen || () { x |= Erzeugt() + Größer(1; 2). }\n"), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_rumpf.sss",
        "Ersteller || #import \"std/ersteller.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Zustand || schablone { bank | *Ersteller/Werkbank. früh | G32. }\n"
        "Beschreibe || (s | *Selbst/Symbol)\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s)\n"
        "    {\n"
        "        /Etwas(k) =>\n"
        "        {\n"
        "            ## Bis zur Wurzel der Datei zurück, und das letzte Kind hat einen Bezug oder Typ wie jeder andere Knoten\n"
        "            wurzel | Ersteller/Knotenkennung = k.\n"
        "            offen | Bool = wahr.\n"
        "            solange offen { weiche wurzel/Eltern() { /Etwas(x) => { wurzel = x. } /Nichts => { offen = unwahr. } } }\n"
        "            weiche wurzel/Art() { /Datei => { } sonst => { annahme(unwahr). } }\n"
        "            weiche k/Art() { /AnweisungBlock => { } sonst => { annahme(unwahr). } }\n"
        "            AusgabeZeile(\"{} {} {}\"; s/name; k/Kinder()/länge; k/Text()).\n"
        "        }\n"
        "        /Nichts => { AusgabeZeile(\"{} ohne\"; s/name). }\n"
        "    }\n"
        "}\n"
        "Behandle || (z | *Zustand; e | Ersteller/Ereignis) -> Ersteller/Antwort\n"
        "{\n"
        "    weiche e\n"
        "    {\n"
        "        /Deklaration(d) => { wenn d/datei == \"ziel.sss\" { weiche Ersteller/Rumpf(d/symbol) { /Etwas(k) => { z/früh += 1. } /Nichts => { } } } }\n"
        "        sonst => { }\n"
        "    }\n"
        "    ergo /Weiter.\n"
        "}\n"
        "Eigen || () { }\n"
        "Ausführen || (args | []Text)\n"
        "{\n"
        "    bank |= Ersteller/Werkbank/Neu(\"w\").\n"
        "    bank/einstellungen/backend = /Vm.\n"
        "    bank/einstellungen/arbeitsverzeichnis = \"e\".\n"
        "    bank/FügeDateiHinzu(\"qs_wb_rumpf_ziel.sss\").\n"
        "    z | Zustand = { /bank = &bank }.\n"
        "    bank/Abonniere(Behandle; &z).\n"
        "    annahme(bank/Erstellen()).\n"
        "    letztes | *Selbst/Symbol = Selbst/Info(Eigen).\n"
        "    für s | bank/Deklarationen()\n"
        "    {\n"
        "        wenn s/name == \"Grüße\" { letztes = s. }\n"
        "        Beschreibe(s).\n"
        "        für m | s/methoden { Beschreibe(m/signatur). }\n"
        "    }\n"
        "    bank/Zerstöre().\n"
        "    AusgabeZeile(\"zerstört\").\n"
        "    Beschreibe(letztes).\n"
        "}\n"), "Programm schreiben");
    const char* lauf[] = { "e/qs_wb_rumpf.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, lauf, 1, &code, ausgabe), "Ersteller starten");
    static const char* const erwartet[] = {
        "\nTeil 1 { ergo 7. }", "\nGrüße 2 { n |= 3. ergo n. }", "\nPunkt ohne", "\nZeigbar ohne",
        "\nDoppelt 1 { ergo ego/x * 2. }", "\nZeige 0 { }", "\nVorgabe 1 { ergo 5. }",
        "\nGrößer 2 { wenn a > b { ergo a. } ergo b. }", "\nErzeugt 1 { ergo 1. }",
        // Den Block, den die Semantik um den Rumpf der Startroutine legt, sieht man nicht
        "\nAusführen 1 { x |= Erzeugt() + Größer(1; 2). }",
        "\nzerstört", "Symbol aus »Info« oder einer Werkbank, die es noch gibt",
    };
    for (size_t i = 0; i < sizeof(erwartet) / sizeof(erwartet[0]); ++i)
    {
        if (strstr(ausgabe, erwartet[i]) == NULL)
        {
            printf("\n  Es fehlt: %s\n%s\n", erwartet[i], ausgabe);
            TEST_ANNAHME(false, "Rumpf aus der Werkbank");
        }
    }
    TEST_ANNAHME(code != 0, "nach »Zerstöre« ein Laufzeitfehler");
    return prüfung_ergebnis_erfolg();
}

// Routinen, die Fäden starten könnten, stören eine Werkbank nur, wenn das Programm sie auch erreicht (sss-psbp)
Prüfung_Ergebnis
werkbank_prüfer_fäden_prüfen(BIS_betriebssystem_t* bs)
{
    static const char ohne[] =
        "#import \"std/kern.sss\".\n#import \"std/ea.sss\".\n#import \"std/ersteller.sss\".\n"
        "System || #import \"std/system.sss\".\n" // bringt über std/datei.sss die Fäden mit
        "Ausführen || () -> G32\n"
        "{\n"
        "  bank |= Werkbank/Neu(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeDateiHinzu(»e/qs_wb_ziel.sss«).\n"
        "  AusgabeZeile(»gebaut={} argumente={}«; bank/Erstellen(); System/Argumente()/länge > 0).\n"
        "  ergo 0.\n"
        "}\n";
    static const char mit[] =
        "#import \"std/kern.sss\".\n#import \"std/ersteller.sss\".\n"
        "Parallel || #import \"std/parallel.sss\".\n"
        "Nichts2 || (x | *N64) { *x = 1. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  x | N64 = 0.\n"
        "  faden; fehler |= Parallel/Starten(Nichts2; &x).\n"
        "  annahme(fehler == Fehler/KeinFehler).\n"
        "  Parallel/Warten(&faden).\n"
        "  #ausgabe x\n"
        "  bank |= Werkbank/Neu(»w«).\n"
        "  final bank/Zerstöre().\n"
        "  ergo 0.\n"
        "}\n";
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "e/qs_wb_faeden.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_ziel.sss", qs_wb_ziel), "Ziel schreiben");
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_faeden.sss", ohne), "Bauskript schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, "gebaut=wahr argumente=wahr") == NULL)
    {
        printf("\n%s\n", ausgabe);
        TEST_ANNAHME(false, "Werkbank mit std/system");
    }
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_faeden.sss", mit), "Bauskript schreiben");
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    if (code == 0 || strstr(ausgabe, "Die Werkbank geht noch nicht in einem Programm, das Fäden startet") == NULL)
    {
        printf("\n%s\n", ausgabe);
        TEST_ANNAHME(false, "Werkbank neben einem Faden");
    }
    return prüfung_ergebnis_erfolg();
}

// Eigen- und Gesamtzeit einer Routine in Hundertsteln aus der Rangliste von »--profil«; unwahr, wenn sie fehlt
static w32
qs_wb_profil_zeile(const char* ausgabe, const char* name, d64* eigen, d64* gesamt)
{
    const char* zeile = strstr(ausgabe, "Ausführungszeit je Routine");
    size_t name_länge = strlen(name);
    while (zeile != NULL && (zeile = strchr(zeile, '\n')) != NULL)
    {
        zeile += 1;
        size_t länge = strcspn(zeile, "\r\n");
        char kopie[512];
        if (länge <= name_länge || länge >= sizeof(kopie) ||
            memcmp(zeile + länge - name_länge, name, name_länge) != 0 || zeile[länge - name_länge - 1] != ' ')
        {
            continue;
        }
        memcpy(kopie, zeile, länge);
        kopie[länge] = 0;
        for (char* z = kopie; *z != 0; ++z)
        {
            *z = *z == ',' ? '.' : *z;
        }
        d64 eigen_ms = 0;
        d64 gesamt_ms = 0;
        return sscanf(kopie, "%lf ms %lf %% %lf ms %lf %%", &eigen_ms, eigen, &gesamt_ms, gesamt) == 4;
    }
    return false;
}

// So viele Proben nahm das Profil
static g32
qs_wb_profil_proben(const char* ausgabe)
{
    const char* kopf = strstr(ausgabe, "Ausführungszeit je Routine (");
    const char* anzahl = kopf != NULL ? strstr(kopf, " ms in ") : NULL;
    return anzahl != NULL ? atoi(anzahl + strlen(" ms in ")) : 0;
}

// Auf einem ausgelasteten Rechner kommt statt jeder Millisekunde nur alle 10 bis 30 ms eine Probe. Mit weniger als so
// vielen streuen die Anteile zu weit; dann läuft dasselbe Programm länger
#define QS_WB_PROFIL_PROBEN           100
#define QS_WB_PROFIL_WIEDERHOLUNGEN   20
#define QS_WB_PROFIL_VERLÄNGERUNG_MAX 12

// `Schwer` rechnet viermal so viel wie `Leicht`, beide in der generischen Routine `Mische`. Für %w kommen die
// Wiederholungen, für %s die Runden je Aufruf
#define QS_WB_PROFIL_PROGRAMM                                                                                 \
    "#import \"std/kern.sss\".\n"                                                                             \
    "Mische || (s | N64; x | ?T) -> N64 { ergo (s *% 6364136223846793005) +% 1442695040888963407. }\n"                   \
    "Leicht || (n | N64) -> N64 { s | N64 = 1. i | N64 = 0. solange i < n { s = Mische(s; i). i += 1. } ergo s. }\n" \
    "Schwer || (n | N64) -> N64 { ergo Leicht2(n * 4). }\n"                                                   \
    "Leicht2 || (n | N64) -> N64 { s | N64 = 1. i | N64 = 0. solange i < n { s = Mische(s; i). i += 1. } ergo s. }\n" \
    "Tief || (n | N64) -> N64 { wenn n < 2 { ergo 1. } ergo (n *% Tief(n - 1)) +% 1. }\n"                     \
    "Ausführen || () -> G32\n"                                                                                \
    "{\n"                                                                                                     \
    "  x | N64 = 0. i | N64 = 0.\n"                                                                           \
    "  solange i < %w { x = x +% Leicht(%s). x = x +% Schwer(%s). x = x +% Tief(100). i += 1. }\n"            \
    "  wenn x == 0 { ergo 1. }\n"                                                                             \
    "  ergo 0.\n"                                                                                             \
    "}\n"

static w32
qs_wb_profil_programm_schreiben(BIS_betriebssystem_t* bs, g32 wiederholungen, const char* runden)
{
    char zahl[16];
    snprintf(zahl, sizeof(zahl), "%d", wiederholungen);
    static char programm[4096];
    size_t länge = 0;
    // Das Muster enthält selbst Prozentzeichen: die Zahlen von Hand einsetzen
    for (const char* rest = QS_WB_PROFIL_PROGRAMM; *rest != 0; ++rest)
    {
        const char* wert = rest[0] != '%' ? NULL : rest[1] == 's' ? runden : rest[1] == 'w' ? zahl : NULL;
        if (wert == NULL)
        {
            programm[länge++] = *rest;
            continue;
        }
        memcpy(programm + länge, wert, strlen(wert));
        länge += strlen(wert);
        rest += 1;
    }
    programm[länge] = 0;
    return qs_wb_schreiben(bs, "e/qs_wb_profil.sss", programm);
}

Prüfung_Ergebnis
werkbank_prüfer_profil_prüfen(BIS_betriebssystem_t* bs)
{
    static const struct { const char* runden; g32 anzahl; const char* args[6]; } fälle[] = {
        { "2000000", 4, { "--profil", "--modus", "schnell", "e/qs_wb_profil.sss" } },
        { "1000000", 4, { "--profil", "--modus", "debug", "e/qs_wb_profil.sss" } },
        { "20000", 5, { "--profil", "--modus", "schnell", "--ohne-jit", "e/qs_wb_profil.sss" } },
    };
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    g32 code = -1;
    for (g32 i = 0; i < 3; ++i)
    {
        g32 wiederholungen = QS_WB_PROFIL_WIEDERHOLUNGEN;
        TEST_ANNAHME(qs_wb_profil_programm_schreiben(bs, wiederholungen, fälle[i].runden), "Programm schreiben");
        TEST_ANNAHME(qs_wb_lauf(bs, fälle[i].args, fälle[i].anzahl, &code, ausgabe), "Ersteller starten");
        g32 proben = qs_wb_profil_proben(ausgabe);
        if (code == 0 && proben < QS_WB_PROFIL_PROBEN)
        {
            // Mit Reserve, falls die Proben noch seltener werden
            g32 länger = proben > 0 ? 2 * QS_WB_PROFIL_PROBEN / proben : QS_WB_PROFIL_VERLÄNGERUNG_MAX;
            länger = länger < QS_WB_PROFIL_VERLÄNGERUNG_MAX ? länger : QS_WB_PROFIL_VERLÄNGERUNG_MAX;
            wiederholungen *= länger;
            TEST_ANNAHME(qs_wb_profil_programm_schreiben(bs, wiederholungen, fälle[i].runden), "Programm schreiben");
            TEST_ANNAHME(qs_wb_lauf(bs, fälle[i].args, fälle[i].anzahl, &code, ausgabe), "Ersteller starten");
        }
        d64 eigen = 0, leicht = 0, schwer = 0, alles = 0, mische = 0, tief = 0;
        w32 gefunden = code == 0 && qs_wb_profil_zeile(ausgabe, "Leicht", &eigen, &leicht) &&
            qs_wb_profil_zeile(ausgabe, "Schwer", &eigen, &schwer) &&
            qs_wb_profil_zeile(ausgabe, "Mische[N64]", &mische, &eigen) &&
            qs_wb_profil_zeile(ausgabe, "Ausführen", &eigen, &alles);
        (void)qs_wb_profil_zeile(ausgabe, "Tief", &eigen, &tief); // läuft vielleicht zu kurz
        // Weite Grenzen: Erwartet ist das Vierfache, aber 100 Proben streuen noch
        if (!gefunden || schwer < 1.5 * leicht || leicht < 3.0 || mische <= 0.0 || alles < 99.0 || tief > 100.0)
        {
            printf("\n  Fall %d, %d Wiederholungen:\n%s\n", i, wiederholungen, ausgabe);
            TEST_ANNAHME(false, "Verhältnis im Profil");
        }
    }

    const char* nativ[] = { "--profil", "--backend", "x64", "--check", "e/qs_wb_profil.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, nativ, 5, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0 && strstr(ausgabe, "Ein Profil gibt es nur für die VM") != NULL, "Profil nativ");
    const char* rennen[] = { "--profil", "--datenrennen", "e/qs_wb_profil.sss" };
    TEST_ANNAHME(qs_wb_lauf(bs, rennen, 3, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0 && strstr(ausgabe, "nicht zusammen mit der Suche nach Datenrennen") != NULL,
        "Profil mit Datenrennen");
    return prüfung_ergebnis_erfolg();
}

#if defined(_WIN32)
#define QS_WB_SCHLAFEN "Bs || fremd »kernel32« { Sleep || (ms | N32). }\nPause || () { Bs/Sleep(150). }\n"
#define QS_WB_SCHLAFEN_NAME "fremd::Bs::Sleep (fremd)"
#else
#define QS_WB_SCHLAFEN "Bs || fremd »c« { usleep || (us | N32) -> G32. }\nPause || () { #ausgabe Bs/usleep(150000) }\n"
#define QS_WB_SCHLAFEN_NAME "fremd::Bs::usleep (fremd)"
#endif

// Zeit in C gehört der C-Routine, und jeder Faden zählt für sich
Prüfung_Ergebnis
werkbank_prüfer_profil_fäden_prüfen(BIS_betriebssystem_t* bs)
{
    static const char programm[] =
        "#import \"std/kern.sss\".\n"
        "Parallel || #import \"std/parallel.sss\".\n"
        QS_WB_SCHLAFEN
        "Rechne || (x | *N64)\n"
        "{ s | N64 = 1. i | N64 = 0. solange i < 200000000 { s = (s *% 31) +% i. i += 1. } *x = s. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  a | N64 = 0.\n"
        "  faden; fehler |= Parallel/Starten(Rechne; &a).\n"
        "  annahme(fehler == Fehler/KeinFehler).\n"
        "  Pause().\n"
        "  Parallel/Warten(&faden).\n"
        "  Pause().\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_profil_faden.sss", programm), "Programm schreiben");
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "--profil", "--modus", "schnell", "e/qs_wb_profil_faden.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 4, &code, ausgabe), "Ersteller starten");
    d64 schlafen = 0, rechnen = 0, pause_eigen = 0, pause = 0, gesamt = 0;
    w32 gefunden = code == 0 && qs_wb_profil_zeile(ausgabe, QS_WB_SCHLAFEN_NAME, &schlafen, &gesamt) &&
        qs_wb_profil_zeile(ausgabe, "Rechne", &rechnen, &gesamt) &&
        qs_wb_profil_zeile(ausgabe, "Pause", &pause_eigen, &pause);
    // Auf einem ausgelasteten Rechner dauert das Rechnen mehrfach so lange, das Schlafen nicht
    if (!gefunden || schlafen < 5.0 || rechnen < 2.0 || pause < schlafen || pause_eigen > schlafen)
    {
        printf("\n%s\n", ausgabe);
        TEST_ANNAHME(false, "Profil mit Fäden und C-Aufruf");
    }
    return prüfung_ergebnis_erfolg();
}

// Zeit bekommt nur die Faser, die gerade läuft: 100 wartende zählten sonst zusammen 50 s
Prüfung_Ergebnis
werkbank_prüfer_profil_fasern_prüfen(BIS_betriebssystem_t* bs)
{
    static const char programm[] =
        "#import \"std/kern.sss\".\n"
        "Parallel || #import \"std/parallel.sss\". Faser || #import \"std/faser.sss\".\n"
        "fertig | Parallel/Semaphor. zahlen | [4]N64.\n"
        "Rechne || (x | *N64)\n"
        "{ s | N64 = 1. i | N64 = 0. solange i < 200000000 { s = (s *% 31) +% i. i += 1. } *x = s. fertig/Abgeben(). }\n"
        "Warte || (x | *N64) { Parallel/Schlafen(500). fertig/Abgeben(). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  für i | 0..100 { f |= Faser/Starten(Warte; &zahlen[0]). annahme(f/IstIo()). }\n"
        "  für i | 0..4 { f |= Faser/Starten(Rechne; &zahlen[i]). annahme(f/IstIo()). }\n"
        "  für i | 0..104 { fertig/Nehmen(). }\n"
        "  ergo 0.\n"
        "}\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_profil_faser.sss", programm), "Programm schreiben");
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "--profil", "--modus", "schnell", "e/qs_wb_profil_faser.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 4, &code, ausgabe), "Ersteller starten");
    d64 rechnen = 0, warten = 0, gesamt = 0;
    w32 gefunden = code == 0 && qs_wb_profil_zeile(ausgabe, "Rechne", &rechnen, &gesamt);
    (void)qs_wb_profil_zeile(ausgabe, "Warte", &gesamt, &warten); // läuft vielleicht zu kurz
    if (!gefunden || rechnen < 10.0 || warten > 50.0)
    {
        printf("\n%s\n", ausgabe);
        TEST_ANNAHME(false, "Profil mit Fasern");
    }
    return prüfung_ergebnis_erfolg();
}

// Die Ereignisse kommen nach »Ausführung« und vor »Fertig«, die längste Eigenzeit zuerst, und nur auf Wunsch
Prüfung_Ergebnis
werkbank_prüfer_profil_ereignisse_prüfen(BIS_betriebssystem_t* bs)
{
    // `Viel` rechnet einige Zehntelsekunden: Auf einem ausgelasteten Rechner kommt der Uhrfaden sonst nie dran
    static const char programm[] =
        "#import \"std/kern.sss\".\n#import \"std/ea.sss\".\n#import \"std/zeit.sss\".\n#import \"std/ersteller.sss\".\n"
        "#import \"std/ersteller_statistik.sss\".\n"
        "Z || schablone { anzahl | G32. letzte | G64. proben | G64. gelaufen | Bool. fertig | Bool. gut | Bool. }\n"
        "B || (z | *Z; e | Ereignis) -> Antwort\n"
        "{\n"
        "  weiche e\n"
        "  {\n"
        "    /PhaseBeendet(p) => { wenn p/phase == Phase/Ausführung { z/gelaufen = wahr. } }\n"
        "    /RoutineAusgeführt(r) =>\n"
        "    {\n"
        "      eigen |= r/eigen/AlsNanosekunden().\n"
        "      wenn z/anzahl == 0 { z/letzte = eigen. AusgabeZeile(»erste {} {} {}«; r/routine; r/datei; r/zeile). }\n"
        "      wenn eigen > z/letzte ∨ r/gesamt/AlsNanosekunden() < eigen ∨ ¬z/gelaufen ∨ z/fertig { z/gut = unwahr. }\n"
        "      z/letzte = eigen.\n"
        "      z/proben += r/proben.\n"
        "      z/anzahl += 1.\n"
        "    }\n"
        "    /Fertig(f) => { z/fertig = wahr. }\n"
        "    sonst => { }\n"
        "  }\n"
        "  ergo /Weiter.\n"
        "}\n"
        "Baue || (messen | Bool)\n"
        "{\n"
        "  z | Z = { /gut = wahr }.\n"
        "  bank |= Werkbank/Neu(»p«).\n"
        "  final bank/Zerstöre().\n"
        "  bank/FügeQuelltextHinzu(»ziel.sss«; »Viel || (n | N64) -> N64\n"
        "{ s | N64 = 1. i | N64 = 0. solange i < n { s = (s *% 31) +% i. i += 1. } ergo s. }\n"
        "Ausführen || () -> G32 { wenn Viel(400000000) == 0 { ergo 1. } ergo 0. }«).\n"
        "  bank/einstellungen/modus = /Schnell.\n"
        "  bank/einstellungen/profil = messen.\n"
        "  bank/Abonniere(B; &z).\n"
        "  stat | Statistik.\n"
        "  final stat/Freigeben().\n"
        "  stat/Abonniere(&bank).\n"
        "  #ausgabe bank/Erstellen()\n"
        "  stat/GibLauf().\n"
        "  AusgabeZeile(»gut={} mehrere={} proben={} fertig={}«; z/gut; z/anzahl > 1; z/proben > 0; z/fertig).\n"
        "}\n"
        "Ausführen || () -> G32 { Baue(unwahr). Baue(wahr). ergo 0. }\n";
    TEST_ANNAHME(qs_wb_schreiben(bs, "e/qs_wb_profil_bau.sss", programm), "Bauskript schreiben");
    static char ausgabe[QS_WB_AUSGABE_GRÖSSE];
    const char* args[] = { "e/qs_wb_profil_bau.sss" };
    g32 code = -1;
    TEST_ANNAHME(qs_wb_lauf(bs, args, 1, &code, ausgabe), "Ersteller starten");
    const char* ohne = strstr(ausgabe, "gut=wahr mehrere=unwahr proben=unwahr fertig=wahr");
    const char* mit = strstr(ausgabe, "gut=wahr mehrere=wahr proben=wahr fertig=wahr");
    const char* erste = strstr(ausgabe, "erste Viel ziel.sss 1");
    d64 eigen = 0, gesamt = 0;
    w32 rangliste = strstr(ausgabe, "Profil: Der Lauf war zu kurz") != NULL && // der Bau ohne Profil
        qs_wb_profil_zeile(ausgabe, "Viel", &eigen, &gesamt) && eigen > 50.0; // std/ersteller_statistik.sss
    if (code != 0 || ohne == NULL || erste == NULL || mit == NULL || erste < ohne || mit < erste || !rangliste)
    {
        printf("\n%s\n", ausgabe);
        TEST_ANNAHME(false, "Ereignisse des Profils");
    }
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
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: std/system und Fäden (sss-psbp)"), werkbank_prüfer_fäden_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank und Kommandozeile: Profil je Routine (sss-bth)"), werkbank_prüfer_profil_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank und Kommandozeile: Profil mit Fäden und C-Aufruf (sss-bth)"), werkbank_prüfer_profil_fäden_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank und Kommandozeile: Profil mit Fasern (sss-sfsk.6)"), werkbank_prüfer_profil_fasern_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Ereignisse des Profils (sss-bth)"), werkbank_prüfer_profil_ereignisse_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Deklarationen, Module und Lebensdauer"), werkbank_prüfer_deklarationen_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Quelltext hinzufügen und einspeisen"), werkbank_prüfer_einspeisen_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Spiegeltest Knotenart (C <-> std/ersteller.sss)"), werkbank_prüfer_knotenart_spiegel_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Syntaxbaum lesen, ändern, Typ/Bezug und Lebensdauer"), werkbank_prüfer_syntaxbaum_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank: Rumpf einer Routine"), werkbank_prüfer_rumpf_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Werkbank und Kommandozeile: Programmparameter (sss-by8.3)"), werkbank_prüfer_programmparameter_prüfen, ausgabe);
    werkbank_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Kommandozeile: Lauf ohne Schrittgrenze"), werkbank_prüfer_lange_läufe_prüfen, ausgabe);
}
