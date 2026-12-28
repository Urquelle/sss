// Prüfungen für eingefügten Code (k/code-generation.md, sss-4qj.1). Nutzt die Hilfen aus bedingt_prüfungen.c,
// fremd_prüfungen.c und lsp_prüfungen.c.
#include "einfügen_prüfungen.h"

#include "spf/bau.h"
#include "spf/einfügung.h"

static void
einfügen_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Einfügen_Prüfer* prüfer,
    BIS_text_t name,
    Einfügen_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Einfügen_Prüfer
einfügen_prüfer(void)
{
    Einfügen_Prüfer erg = {0};
    return erg;
}

void
einfügen_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer, FILE* ausgabe)
{
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen in Listen, Rümpfen und Generik"), einfügen_prüfer_lauf_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen: Reihenfolge und Abhängigkeiten"), einfügen_prüfer_reihenfolge_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen: Diagnosen"), einfügen_prüfer_diagnosen_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen: Ablage in .sss/"), einfügen_prüfer_ablage_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen im Editor"), einfügen_prüfer_editor_prüfen, ausgabe);
}

// Läuft ohne Fehler, und jede `annahme` hält
static w32
qs_einfügen_läuft(const char* quelle)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    char ausgabe[256];
    SPF_backend_ergebnis_t erg =
        qs_fremd_vm_lauf(&sp, bis_bs(), quelle, SPF_OPT_STUFE_O0, NULL, ausgabe, (g64)sizeof(ausgabe));
    if (!erg.erfolgreich)
    {
        printf("\n  %.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
    }
    w32 gelungen = erg.erfolgreich;
    bis_speicher_arena_zerstören(&sp);
    return gelungen;
}

Prüfung_Ergebnis
einfügen_prüfer_lauf_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    TEST_ANNAHME(qs_einfügen_läuft(
        "Punkt || schablone { x | G32. #einfügen \"y | G32. z | G32.\". }\n"
        "Form || variante { Kreis | G32. #einfügen \"Leer. Linie | G32.\". }\n"
        "V || vertrag { A || (*ego) -> G32. B || (*ego) -> G32. }\n"
        "impl V für Punkt { #einfügen \"A || (*ego) -> G32 { ergo ego/x. }  B || (*ego) -> G32 { ergo ego/y + ego/z. }\". }\n"
        "impl Punkt { Summe || (*ego) -> G32 { #einfügen \"s | G32 = ego/x + ego/y.\". ergo s + ego/z. } }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  x | G32 = 1.\n"
        "  #einfügen \"y | G32 = x + 1.\".\n"
        "  p | Punkt = { 1; y; 3 }.\n"
        "  annahme(p/A() == 1). annahme(p/B() == 5). annahme(p/Summe() == 6).\n"
        "  f | Form = /Linie(7).\n"
        "  weiche f { /Linie(l) => { annahme(l == 7). } sonst => { unerreichbar. } }\n"
        "  { #einfügen \"y | G32 = 9. annahme(y == 9).\". }\n"
        "  #einfügen \"\".\n"
        "  annahme(y == 2).\n"
        "  ergo 0.\n"
        "}\n"), "Listen und Namen wie von Hand getippt");

    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/speicher.sss\".\n"
        "Fall || (w | ?T) -> G32\n"
        "{\n"
        "  #wenn T == G32 { #einfügen \"a | G32 = 5. ergo a.\". }\n"
        "  sonst { #einfügen \"K || 7. b | G32 = K. #wenn T == Text { ergo b + 1. } sonst { #einfügen »ergo b.«. }\". }\n"
        "}\n"
        "Kiste[T] || schablone { wert | T. #einfügen \"zwei | T.\". }\n"
        "Rumpf || (g | N64) -> Text { wenn g == 1 { ergo \"ergo 1.\". } ergo \"ergo 2.\". }\n"
        "Breite || (w | ?T) -> G32 { #einfügen Rumpf(TypGröße(T)). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  k | Kiste[G32] = { 1; 2 }.\n"
        "  annahme(Fall(1) == 5). annahme(Fall(\"x\") == 8). annahme(Fall(wahr) == 7). annahme(k/zwei == 2).\n"
        "  a | N8 = 1. b | N64 = 1.\n"
        "  annahme(Breite(a) == 1). annahme(Breite(b) == 2).\n"
        "  ergo 0.\n"
        "}\n"), "Generik: je Ausprägung ein eigener Text");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_reihenfolge_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    // Jede Zeile braucht etwas, das erst eine spätere liefert
    TEST_ANNAHME(qs_einfügen_läuft(
        "#wenn A == 4 { #einfügen \"Z || 1.\". } sonst { Z || 2. }\n"
        "#einfügen \"A || C + 1.\".\n"
        "#einfügen Text_C().\n"
        "#einfügen \"Text_C || () -> Text { ergo »B || 2. #einfügen \\\"C || B + 1.\\\".«. }\".\n"
        "Ausführen || () -> G32 { annahme(Z == 1). annahme(A == 4). ergo 0. }\n"), "wartet auf fehlende Namen");

    BIS_betriebssystem_t bs = bis_bs();
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#einfügen A.\n#einfügen B.\nAusführen || () { }\n",
        "Zyklus in #einfügen: »A« ist nirgends deklariert"), "zwei warten aufeinander");
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "G || () -> Text { #einfügen G(). ergo \"\". }\nAusführen || () { }\n",
        "Zyklus in #einfügen: der Text hängt von Code ab"), "braucht sich selbst");
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "T || () -> Text { ergo \"#einfügen T().\". }\n#einfügen T().\nAusführen || () { }\n",
        "#einfügen ist zu tief verschachtelt (höchstens 16 Ebenen): qs_bedingt.sss:2 →"), "Tiefe mit Kette");
    // Ohne ein anderes offenes #einfügen bleibt es bei der gewöhnlichen Meldung
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#einfügen Fehlt.\nAusführen || () { }\n", "Unbekannter Bezeichner 'Fehlt'"), "unbekannter Name");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    static const struct
    {
        const char* quelle;
        const char* teil;
    } fälle[] = {
        { "#einfügen 5.\nAusführen || () { }\n", "#einfügen erwartet einen Text." },
        { "F || (w | ?T) { #wenn T == G32 { #einfügen 5. } }\nAusführen || () { F(1). }\n", "#einfügen erwartet einen Text." },
        { "#einfügen \"X || () { }\".\nX || () { }\nAusführen || () { }\n", "'X' ist bereits vorhanden" },
        { "Ausführen || () { #einfügen \"a | G32 = 1. a | G32 = 2.\". }\n", "'a' ist bereits vorhanden" },
        { "S || schablone { #einfügen \"a | G32. }\". }\nAusführen || () { }\n", "Eingefügter Code endet in der Klammer" },
        { "V || vertrag { #einfügen \"A || (*ego).\". }\nAusführen || () { }\n", "#einfügen steht nicht in einem 'vertrag'" },
        { "#einfügen \"#parameter ( N | G32 = 1 ).\".\nAusführen || () { }\n", "#parameter steht nicht in eingefügtem Code" },
        { "C || #bibliothek »c«.\nfremd C { abs || (g | G32) -> G32. }\n"
          "T || () -> Text { wenn abs(1) == 1 { ergo \"\". } ergo \"\". }\n#einfügen T().\nAusführen || () { }\n",
          "dürfen keinen fremden Code erreichen" },
        // Mitglieder aus einem `#einfügen` gehören zum Block, was dahinter steht, nicht
        { "C || #bibliothek »c«.\nfremd C { #einfügen \"abs || (g | G32) -> G32.\". }\n"
          "T || () -> Text { wenn abs(1) == 1 { ergo \"\". } ergo \"\". }\n#einfügen T().\nAusführen || () { }\n",
          "dürfen keinen fremden Code erreichen" },
        { "F || (w | ?T) { #wenn T == G32 { #einfügen \"#lade »x.sss«.\". } }\nAusführen || () { F(1). }\n",
          "#lade und #import stehen nicht in einem vom Parameter abhängigen Zweig" },
        { "E || () -> Text { solange wahr { } ergo \"\". }\n#einfügen E().\nAusführen || () { }\n", "Schrittanzahl" },
    };
    BIS_betriebssystem_t bs = bis_bs();
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        if (!qs_bedingt_meldet(bs, false, fälle[i].quelle, fälle[i].teil))
        {
            printf("\n  Fall %d: »%s« fehlt\n", (int)i, fälle[i].teil);
            TEST_ANNAHME(false, "Diagnose fehlt");
        }
    }
    return prüfung_ergebnis_erfolg();
}

typedef struct QS_einfügen_meldungen_t
{
    g32 fehler;
    g32 warnungen;
    char pfad[256]; // Datei der letzten Meldung
} QS_einfügen_meldungen_t;

static void
qs_einfügen_melden(void* kontext, SPF_meldung_t* meldung)
{
    QS_einfügen_meldungen_t* m = kontext;
    if (meldung->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
    {
        m->fehler += 1;
    }
    else
    {
        m->warnungen += 1;
    }
    BIS_text_t datei = meldung->spanne.von.quelldatei;
    snprintf(m->pfad, sizeof(m->pfad), "%.*s", (int)datei.größe, datei.größe > 0 ? datei.daten : "");
}

static QS_einfügen_meldungen_t
qs_einfügen_bauen(BIS_betriebssystem_t bs, const char* datei, const char* quelle)
{
    QS_einfügen_meldungen_t erg = {0};
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    bis_bs_datei_schreiben(&bs, bis_text((char*)datei), bis_text((char*)quelle));
    SPF_bau_einstellungen_t e = {
        .nur_prüfen = true, .opt = -1, .Melden = qs_einfügen_melden, .melden_kontext = &erg };
    spf_bau_übersetzen(&sch, &e, bis_text((char*)datei), NULL);
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

static w32
qs_einfügen_gibt_es(BIS_betriebssystem_t bs, const char* pfad, const char* teil)
{
    BIS_datei_t datei = {0};
    if (!bs.DateiEinlesen(bis_text((char*)pfad), &datei))
    {
        return false;
    }
    char inhalt[1024];
    snprintf(inhalt, sizeof(inhalt), "%.*s", (int)datei.inhalt.größe, datei.inhalt.daten);
    bis_bs_datei_freigeben(&bs, &datei);
    return strstr(inhalt, teil) != NULL;
}

Prüfung_Ergebnis
einfügen_prüfer_ablage_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    static const char* const datei = "e/qs_einfügen/haupt.sss";
    static const char* const eins = "e/qs_einfügen/.sss/haupt/haupt_1_1.sss";
    static const char* const eigene = "e/qs_einfügen/.sss/haupt/notiz.sss";
    TEST_ANNAHME(bis_bs_verzeichnis_anlegen("e/qs_einfügen"), "Ordner anlegen");
    TEST_ANNAHME(bis_bs_verzeichnis_anlegen("e/qs_einfügen"), "ein vorhandener Ordner zählt");

    QS_einfügen_meldungen_t m = qs_einfügen_bauen(bs, datei,
        "#einfügen \"X || 5.\".\n"
        "F || (w | ?T) { #wenn T == G32 { #einfügen \"b | T = w.\". } }\n"
        "Ausführen || () { F(X). }\n");
    TEST_ANNAHME_GL_G32(0, m.fehler, "fehlerfrei");
    TEST_ANNAHME(qs_einfügen_gibt_es(bs, eins, "## Erzeugt von #einfügen in haupt.sss, Zeile 1."), "Kopfzeile");
    TEST_ANNAHME(qs_einfügen_gibt_es(bs, eins, "\nX || 5.\n"), "Text");
    TEST_ANNAHME(qs_einfügen_gibt_es(bs, "e/qs_einfügen/.sss/haupt/haupt_2_34_G32.sss", "b | T = w."), "je Ausprägung");

    // Nach Fehlern bleibt alles liegen, und die Meldung zeigt in die Datei
    bis_bs_datei_schreiben(&bs, bis_text((char*)eigene), bis_text("## von Hand\n"));
    m = qs_einfügen_bauen(bs, datei, "Ausführen || () { #einfügen \"x | G32 = nichts.\". }\n");
    TEST_ANNAHME_GL_G32(1, m.fehler, "ein Fehler");
    TEST_ANNAHME(strcmp(m.pfad, "e/qs_einfügen/.sss/haupt/haupt_1_19.sss") == 0, "Meldung zeigt in die Datei");
    TEST_ANNAHME(qs_einfügen_gibt_es(bs, m.pfad, "nichts"), "auch nach Fehlern geschrieben");
    TEST_ANNAHME(qs_einfügen_gibt_es(bs, eins, "X || 5."), "nichts gelöscht");

    m = qs_einfügen_bauen(bs, datei, "Ausführen || () { }\n");
    TEST_ANNAHME(!qs_einfügen_gibt_es(bs, eins, ""), "verwaiste Datei entfernt");
    TEST_ANNAHME(qs_einfügen_gibt_es(bs, eigene, "von Hand"), "fremde Datei bleibt");
    bis_bs_datei_löschen(&bs, bis_text((char*)eigene));
    qs_einfügen_bauen(bs, datei, "#einfügen \"X || 5.\".\nAusführen || () { }\n");
    qs_einfügen_bauen(bs, datei, "Ausführen || () { }\n");
    TEST_ANNAHME(!bis_bs_verzeichnis_löschen("e/qs_einfügen/.sss"), "leere Ordner entfernt");

    // Kein Platz für den Ordner: Es bleibt bei einem Hinweis
    bis_bs_datei_schreiben(&bs, bis_text("e/qs_einfügen/.sss"), bis_text("x"));
    m = qs_einfügen_bauen(bs, datei, "#einfügen \"X || 5.\".\nAusführen || () { }\n");
    TEST_ANNAHME_GL_G32(0, m.fehler, "kein Fehler");
    TEST_ANNAHME_GL_G32(1, m.warnungen, "ein Hinweis");
    bis_bs_datei_löschen(&bs, bis_text("e/qs_einfügen/.sss"));
    bis_bs_datei_löschen(&bs, bis_text((char*)datei));
    TEST_ANNAHME(bis_bs_verzeichnis_löschen("e/qs_einfügen"), "sonst liegt nichts mehr da");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_editor_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, bis_bs(), 1);
    BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///e/qs_einfügen_editor.sss",
        "X || (g | G32) { }\nAusführen || ()\n{\n    #einfügen \"X(nichts).\".\n}\n");
    TEST_ANNAHME_IST_NICHT_NULL(d, "Diagnosen");
    TEST_ANNAHME_GL_G32(1, (g32)bis_json_feld_anzahl(d), "eine Meldung");
    BIS_json_wert_t* m = bis_json_feld_element(d, 0);
    BIS_json_wert_t* von = bis_json_objekt_feld(bis_json_objekt_feld(m, "range"), "start");
    TEST_ANNAHME_GL_G32(3, (g32)bis_json_ganz_wert(bis_json_objekt_feld(von, "line"), -1), "an der Zeile des #einfügen");
    char text[512];
    BIS_text_t nachricht = bis_json_text_wert(bis_json_objekt_feld(m, "message"));
    snprintf(text, sizeof(text), "%.*s", (int)nachricht.größe, nachricht.daten);
    TEST_ANNAHME(strstr(text, "im eingefügten Code: X(nichts).") != NULL, "mit der erzeugten Zeile");
    TEST_ANNAHME(!bis_bs_verzeichnis_löschen("e/.sss"), "der Editor schreibt nichts");
    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
