// Prüfungen für eingefügten Code (k/code-generation.md, sss-4qj.1 bis .4, sss-527n). Nutzt die Hilfen aus bedingt_prüfungen.c,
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
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen in Ausdrücken"), einfügen_prüfer_ausdruck_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#einfügen: Diagnosen"), einfügen_prüfer_diagnosen_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code und seine Lücken"), einfügen_prüfer_code_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code: Diagnosen"), einfügen_prüfer_code_diagnosen_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code: nur beim Erstellen"), einfügen_prüfer_code_laufzeit_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code: Knoten lesen und wieder einfügen"), einfügen_prüfer_knoten_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code: Knoten, Formen von Code()"), einfügen_prüfer_knoten_code_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code: Knoten, Diagnosen"), einfügen_prüfer_knoten_diagnosen_prüfen, ausgabe);
    einfügen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#code: Rumpf einer Routine"), einfügen_prüfer_rumpf_prüfen, ausgabe);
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
einfügen_prüfer_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/kern.sss\".\n"
        "Punkt || schablone { x | G32 = #einfügen \"3 + 4\". y | G32. }\n"
        "K || #einfügen \"L + 1\".\n"
        "L || (#einfügen \"M\") * 3.\n"
        "M || 2.\n"
        "global | G32 = 2 * #einfügen \"M + 3\".\n"
        "Mit || (a, b | G32 = #einfügen \"M + 5\") -> G32 { ergo a + b. }\n"
        "Wende || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  a | G32 = 3. b | G32 = 4.\n"
        "  annahme(2 * (#einfügen \"a + b\") == 14).\n"
        "  annahme(K == 7 ∧ L == 6 ∧ global == 10).\n"
        "  annahme(Mit() == 14 ∧ Mit(1) == 8 ∧ Mit(1; 2) == 3).\n"
        "  c | N8 = #einfügen \"200\". annahme(c == 200).\n"
        "  t | Text = #einfügen \"\\\"x\\\"\". annahme(t == \"x\").\n"
        "  p | Punkt = #einfügen \"{ /y = a }\". annahme(p/x == 7 ∧ p/y == 3).\n"
        "  f | [#einfügen \"2 + 1\"]G32 = { 1; 2; 3 }. annahme(f[#einfügen \"M\"] == 3).\n"
        "  s | G32 = 0. für i | #einfügen \"0..4\" { s += i. } annahme(s == 6).\n"
        "  annahme(Wende(#einfügen \"(q | G32) -> G32 { ergo q * 5. }\"; 3) == 15).\n"
        "  annahme(-(#einfügen \"a\") == -3 ∧ (#einfügen #einfügen \"\\\"a\\\"\") == 3).\n"
        "  KK || #einfügen \"M * 7\". #wenn KK == 14 { s = 1. } annahme(s == 1).\n"
        "  wenn #einfügen \"a == 3\" { s = 2. } annahme(s == 2).\n"
        "  (#einfügen \"a\") = 9. annahme(a == 9).\n"
        "  ergo 0.\n"
        "}\n"), "zählt wie geklammert, der Typ folgt aus dem Ausdruck");
    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/speicher.sss\".\n"
        "M || 2.\n"
        "Zahl || (g | N64) -> Text { wenn g == 4 { ergo \"w + 1\". } ergo \"w\". }\n"
        "Rechne || (w | ?T) -> T { ergo #einfügen Zahl(TypGröße(T)). }\n"
        "Zweig || (w | ?T) -> G32 { #wenn #einfügen \"T == G32\" { ergo 1. } sonst { ergo 2. } }\n"
        "Fest || (?N | G32) -> G32 { ergo #einfügen \"N * 2\". }\n"
        "Tief || (w | ?T) -> G32\n"
        "{\n"
        "  #einfügen \"KK || 2 * #einfügen »M + 1«. #wenn KK == 6 ∧ T == G32 { ergo KK. } ergo #einfügen Eins(TypGröße(T)).\".\n"
        "}\n"
        "Eins || (g | N64) -> Text { ergo \"1\". }\n"
        "Kiste[T] || schablone { n | G32 = #einfügen Eins(TypGröße(T)). a | T. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  a | G32 = 3. b | N64 = 5. k | Kiste[G32] = {}.\n"
        "  annahme(Rechne(a) == 4 ∧ Rechne(b) == 5).\n"
        "  annahme(Zweig(a) == 1 ∧ Zweig(b) == 2).\n"
        "  annahme(Fest(3) == 6 ∧ Fest(4) == 8).\n"
        "  annahme(Tief(a) == 6 ∧ Tief(b) == 1).\n"
        "  annahme(k/n == 1).\n"
        "  ergo 0.\n"
        "}\n"), "Generik: je Ausprägung ein eigener Ausdruck");
    TEST_ANNAHME(qs_einfügen_läuft(
        "#annahme #einfügen \"A == 42\" \"A\".\n"
        "A || #einfügen \"Später * 2\".\n"
        "#wenn #einfügen Bedingung { B || 1. } sonst { B || 2. }\n"
        "#einfügen \"Später || 21. Bedingung || »C == 8«.\".\n"
        "#wenn A == 42 { C || #einfügen »4 * 2«. }\n"
        "#wenn C == 8 { D || 1. } sonst { D || 2. }\n"
        "Ausführen || () -> G32 { annahme(B == 1 ∧ D == 1). ergo 0. }\n"), "Konstanten und Bedingungen warten auf den Text");

    // 1000 Operatoren im Text und 1000 darum herum gehen, mehr meldet der Ersteller
    static const char* const muster =
        "T || »%s«.\nAusführen || () { a | G32 = 1. x |= (#einfügen %s)%s. annahme(x == 1981). }\n";
    char kette[4096] = "a";
    char quelle[10000];
    for (g32 i = 0; i < 990; ++i)
    {
        memcpy(kette + 1 + 4 * i, " + a", 5);
    }
    snprintf(quelle, sizeof(quelle), muster, kette, "T", kette + 1);
    TEST_ANNAHME(qs_einfügen_läuft(quelle), "lange Ketten");
    snprintf(quelle, sizeof(quelle), muster, kette, "»(#einfügen T) + (a + (a + (a + (a + (a + (a + (a + (a + (a + (a + (a + a)))))))))))«", "");
    TEST_ANNAHME(qs_bedingt_meldet(bis_bs(), false, quelle, "Zu viele Operatoren in einem Ausdruck"), "zu lange Ketten");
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
        { "#einfügen 5.\nAusführen || () { }\n", "#einfügen erwartet einen Text oder Code." },
        { "F || (w | ?T) { #wenn T == G32 { #einfügen 5. } }\nAusführen || () { F(1). }\n", "#einfügen erwartet einen Text oder Code." },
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
        { "Ausführen || () { x |= 2 * #einfügen \"1 + 1. 2\". }\n", "Mehr als ein Ausdruck" },
        { "Ausführen || () { x |= 2 * #einfügen \"1 + 1.\". }\n", "ohne Punkt am Ende" },
        { "K || #einfügen \"1; 2\".\nAusführen || () { }\n", "Mehr als ein Ausdruck" },
        { "F || (w | ?T) -> G32 { ergo #einfügen \"1 T\". }\nAusführen || () { F(1). }\n", "Mehr als ein Ausdruck" },
        { "Ausführen || () { x |= #einfügen \"## leer\". }\n", "genau einen Ausdruck, der Text ist aber leer" },
        { "Ausführen || () { x |= #einfügen 3. }\n", "#einfügen erwartet einen Text oder Code." },
        { "Ausführen || () { n | Text = \"1\". x |= #einfügen n. }\n", "»n« steht erst zur Laufzeit fest" },
        { "Ausführen || () { x | #einfügen \"G32\" = 2. }\n", "#einfügen steht nicht an der Stelle eines Typs." },
        { "K || #einfügen K.\nAusführen || () { }\n", "Zyklus in #einfügen: der Text hängt von Code ab" },
        { "K || #einfügen \"K + 1\".\nAusführen || () { }\n", "»K« hängt von sich selbst ab" },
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

Prüfung_Ergebnis
einfügen_prüfer_code_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/ea.sss\".\n"
        "#import \"std/speicher.sss\".\n"
        "Schutz || #code\n"
        "{\n"
        "    wenn n == 0 { ergo 0. }   ## die Routine an der Einfügestelle hat `n`\n"
        "}\n"
        "Eins || #code { 1 + 1 }\n"
        "Punkt || schablone { x | G32. #einfügen Feld(\"y\"; #code { G32 }). }\n"
        "Form || variante { Kreis | G32. #einfügen Eintrag(\"Leer\"). }\n"
        "Feld || (name | Text; art | Code) -> Code { ergo #code { #(name) | #(art). }. }\n"
        "Eintrag || (name | Text) -> Code { ergo #code { #(name). }. }\n"
        "Setze || (feld | Text; anfang | Code) -> Code { ergo #code { x/#(feld) = #(anfang). }. }\n"
        "Routine || (name | Text; art | Text; n | Text) -> Code\n"
        "{\n"
        "    ergo #code\n"
        "    {\n"
        "        #(name) || (a | #(art)) -> #(art) { b | [#(n)]#(art) = { a; #(n) }. ergo b[0] * b[1]. }\n"
        "    }.\n"
        "}\n"
        "#einfügen Routine(\"Doppelt\"; \"G32\"; \"2\").\n"
        "F || (n | G32) -> G32\n"
        "{\n"
        "    #einfügen Schutz.\n"
        "    ergo 100 : n.\n"
        "}\n"
        "Rahmen || (f | Text; w | Code) -> Code\n"
        "{\n"
        "    ergo #code\n"
        "    {\n"
        "        summe | G32 = 0.\n"
        "        für #(f) | 0..#(w) { summe += #(f). }\n"
        "        wenn #(w) == 4 ∧ summe < #(w) + 3 { summe = -#(w). }\n"
        "        weiche summe { 6 => { summe = 60. } sonst => { summe -= #(w). } }\n"
        "        z | *G32 = &summe.\n"
        "        *z += #(#code { #(w) }).\n"
        "        AusgabeZeile(#(\"\\\"Summe {}\\\"\"); summe).\n"
        "    }.\n"
        "}\n"
        "Id || (w | ?T) -> T { ergo w. }\n"
        "Wahl || (b | G32) -> Code { ergo weiche b { 1 => #code { 11 }. sonst => #code { 12 }. }. }\n"
        "Paar || schablone { links | Code. rechts | Code. }\n"
        "Bilde || () -> Code\n"
        "{\n"
        "    p | Paar = { #code { 1 + 2 }; #code { 4 } }.\n"
        "    q | [2]Code = { p/rechts; p/links }.\n"
        "    c | Code.\n"
        "    Setze2(&c; q[1]).\n"
        "    ergo #code { #(c) * #(q[0]) }.\n"
        "}\n"
        "Setze2 || (z | *Code; w | Code) { *z = w. }\n"
        "Größer || (n | N64) -> Text { wenn n > 4 { ergo \"2\". } ergo \"1\". }\n"
        "Stufe || (w | ?T) -> G32 { ergo #einfügen #code { #(Größer(TypGröße(T))) + 0 }. }\n"
        "A || 1.\n"
        "Zweig || #code { #wenn A == 1 { m = 5. m += 1. } sonst { #fehler »nie«. } }\n"
        "Offen || #code { #fehler \"erst beim Einfügen\". gibt_es_nicht(). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    x | Punkt = { 1; 2 }.\n"
        "    #einfügen Setze(\"y\"; #code { 3 + 4 }).\n"
        "    annahme(x/x == 1 ∧ x/y == 7).\n"
        "    annahme(F(0) == 0 ∧ F(5) == 20 ∧ Doppelt(4) == 8).\n"
        "    annahme(2 * (#einfügen Eins) == 4).\n"
        "    #einfügen Rahmen(\"i\"; #code { 2 + 2 }).\n"
        "    annahme(summe == -4).\n"
        "    annahme((#einfügen Id(#code { 3 })) == 3).\n"
        "    annahme((#einfügen Wahl(1)) + (#einfügen Wahl(2)) == 23).\n"
        "    annahme((#einfügen Bilde()) == 12).\n"
        "    annahme(Stufe(1) == 1 ∧ Stufe(x) == 2).\n"
        "    m | G32 = 0.\n"
        "    #einfügen Zweig.\n"
        "    annahme(m == 6).\n"
        "    #einfügen #code { }.\n"
        "    annahme((#einfügen #einfügen #code { #code { #(\"m\") + 1 } }) == 7).\n"
        "    annahme((#einfügen #code { 2 * #(\"1 + 2 ## Kommentar\") }) == 6).\n"
        "    f | Form = /Leer.\n"
        "    weiche f { /Kreis(r) => { unerreichbar. } /Leer => { } }\n"
        "    ergo 0.\n"
        "}\n"), "Lücken an allen Stellen, Code als Wert beim Erstellen");
    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/speicher.sss\".\n"
        "Zi || (i | G32) -> Text { ergo weiche i { 0 => \"1\". 1 => \"10\". sonst => \"100\". }. }\n"
        "Sammle || (anfang | Code) -> Code\n"
        "{\n"
        "    erg | Code = anfang.\n"
        "    für i | 0..3 { t |= Zi(i). erg = #code { #(erg) s += #(t). }. }\n"
        "    ergo erg.\n"
        "}\n"
        "Viele || () -> Code\n"
        "{\n"
        "    erg | Code = #code { }.\n"
        "    für i | 0..5000 { erg = #code { #(erg). s += 1. }. }\n"
        "    ergo erg.\n"
        "}\n"
        "Gabel || () -> Code\n"
        "{\n"
        "    a | Code = #code { s += 1. }.\n"
        "    a = #code { #(a) s += 10. }.\n"
        "    b |= #code { #(a) s += 100. }.   ## `a` darf davon nichts merken\n"
        "    c |= #code { #(a) s += 1000. }.\n"
        "    ergo #code { #(b) #(c). #(a) }.\n"
        "}\n"
        "Um || (c | Code) -> Code { ergo #code { s += 1. { #(c) } #wenn 1 == 1 { #(c). } sonst { #(c) } }. }\n"
        "Nur || (c | Code) -> Code { ergo #code { #(c) }. }\n"
        "Zwei || (c | Code; d | Code) -> Code { ergo #code { #(c) #(d) }. }\n"
        "Texte || (t | Text) -> Code { ergo #code { #(t). s += 5. }. }\n"
        "Bau || (felder | Code; einträge | Code; kopf | Code; methoden | Code; frei | Code) -> Code\n"
        "{\n"
        "    ergo #code\n"
        "    {\n"
        "        P || schablone { a | G32. #(felder) }\n"
        "        F || variante { Eins. #(einträge) }\n"
        "        V || vertrag { #(kopf) }\n"
        "        impl V für P { #(methoden). }\n"
        "        #(frei)\n"
        "    }.\n"
        "}\n"
        "#einfügen Bau(#code { b | G32. c | G32. }; #code { Zwei. Drei. }; #code { M || (*ego) -> G32. };\n"
        "    #code { M || (*ego) -> G32 { ergo ego/a + ego/b + ego/c. } }; #code { Frei || () -> G32 { ergo 7. } }).\n"
        "Typen || (sicht | Text; zeiger | Code; feld | Code; routine | Code) -> Code\n"
        "{\n"
        "    ergo #code\n"
        "    {\n"
        "        T || (a | #(sicht); b | #(zeiger); f | #(routine)) -> G32 { ergo a[1] + f(*b). }\n"
        "        Kiste[T] || schablone { w | T. }\n"
        "        BYTES || #einfügen \"TypGröße([2]N8)\".\n"
        "        Lege || (k | Kiste[#(zeiger)]; g | N64) -> G32 { x | #(feld) = { 1; 2 }. y | *#(feld) = &x. ergo (*y)[1] + *k/w. }\n"
        "    }.\n"
        "}\n"
        "#einfügen Typen(\"[]G32\"; #code { *G32 }; #code { [2]G32 }; #code { (a | G32) -> G32 }).\n"
        "Größe || (art | Text) -> Code { ergo #code { TypGröße(#(art)) }. }\n"
        "Doppelt || (a | G32) -> G32 { ergo 2 * a. }\n"
        "Hoch || (z | *G32) { *z += 1000. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    s | G32 = 0.\n"
        "    #einfügen Sammle(#code { }). annahme(s == 111). s = 0.\n"
        "    #einfügen Sammle(#code { Hoch(&s) }). annahme(s == 1111). s = 0.\n"
        "    #einfügen Sammle(#code { s += 1000. ## Kommentar\n"
        "    }). annahme(s == 1111). s = 0.\n"
        "    #einfügen Viele(). annahme(s == 5000). s = 0.\n"
        "    #einfügen Gabel(). annahme(s == 1133). s = 0.\n"
        "    #einfügen Um(#code { s += 2. s += 3. }). annahme(s == 11). s = 0.\n"
        "    #einfügen Nur(#code { s += 2. s += 3. }). annahme(s == 5).\n"
        "    annahme(2 * (#einfügen Nur(#code { 1 + 2 })) == 6).\n"
        "    #einfügen Nur(#code { }).\n"
        "    z | *G32 = &s.\n"
        "    #einfügen Zwei(#code { Doppelt(1) }; #code { *z = 3. }). annahme(s == 3). s = 0.\n"
        "    #einfügen Texte(\"s = 1\"). annahme(s == 6). s = 0.\n"
        "    #einfügen Texte(\"s = 1. ## Kommentar.\"). annahme(s == 6). s = 0.\n"
        "    #einfügen Texte(\"\"). annahme(s == 5).\n"
        "    p | P = { 1; 2; 3 }. f | F = /Drei.\n"
        "    annahme(p/M() == 6 ∧ Frei() == 7 ∧ f == /Drei).\n"
        "    x | [2]G32 = { 5; 6 }.\n"
        "    annahme(T(x[..]; &x[0]; Doppelt) == 16).\n"
        "    annahme(Lege({ &x[0] }; BYTES) == 7 ∧ BYTES == 2).\n"
        "    annahme((#einfügen Größe(\"[4]G32\")) == 16).\n"
        "    ergo 0.\n"
        "}\n"), "Lücken für Listen und zusammengesetzte Typen");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_code_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    static const struct { const char* quelle; const char* teil; } fälle[] = {
        { "Ausführen || () { x | G32 = #(\"3\"). }\n",
          "Eine Lücke '#(…)' gibt es nur in '#code { … }'." },
        { "Ausführen || () { #(\"a\") = 3. }\n",
          "Eine Lücke '#(…)' gibt es nur in" },
        { "#(\"a\") || 3.\nAusführen || () { }\n",
          "Eine Lücke '#(…)' gibt es nur in" },
        { "Ausführen || () { x | G32 = 1. ergo x/#(\"a\"). }\n",
          "Eine Lücke '#(…)' gibt es nur in" },
        { "K || #code { x = = 3. }\nAusführen || () { }\n",
          "Ausdruck erwartet" },
        { "K || #code { wenn { }\nAusführen || () { }\n",
          "Zu dieser '{' fehlt die '}'." },
        { "K || #code 3.\nAusführen || () { }\n",
          "Erwartet wird '#code { … }'." },
        { "K || #code { #() }\nAusführen || () { }\n",
          "Die Lücke ist leer" },
        { "K || #code { #code { #code { #code { #code { #code { #code { #code { #code { 3 } } } } } } } } }\nAusführen || () { }\n",
          "#code ist zu tief verschachtelt" },
        { "Ausführen || () { x |= #einfügen #code { #(5) }. }\n",
          "Eine Lücke nimmt einen Text oder Code auf" },
        { "Ausführen || () { x |= #einfügen #code { #(\"\") }. }\n",
          "Der Wert der Lücke #(\"\") ist leer." },
        { "Ausführen || () { #einfügen #code { #(\"a b\") | G32 = 3. }. }\n",
          "Die Lücke #(\"a b\") steht für einen Namen, ihr Wert ist aber »a b«." },
        { "Ausführen || () { #einfügen #code { x | G32 = #(#code { a. b. }). }. }\n",
          "ihr Code ist aber eine Liste von Anweisungen" },
        { "Ausführen || () { x |= #einfügen #code { }. }\n",
          "Hier erwartet #einfügen genau einen Ausdruck" },
        { "Ausführen || () { x |= #einfügen #code { 3. }. }\n",
          "ohne Punkt am Ende" },
        { "K || #code { gibt_es_nicht }\nAusführen || () { x |= #einfügen K. }\n",
          "gibt_es_nicht" },
        { "Ausführen || () { n | Text = \"1\". x |= #einfügen #code { #(n) }. }\n",
          "»n« steht erst zur Laufzeit fest" },
        { "K || #code { 3 } == #code { 3 }.\nAusführen || () { }\n",
          "Code lässt sich nicht vergleichen." },
        { "F || (t | Text) { }\nAusführen || () { F(#code { 3 }). }\n",
          "Datentypen sind nicht kompatibel" },
        { "F || (c | Code) -> Code { ergo #code { x | #(c) = 1. }. }\nAusführen || () { #einfügen F(#code { a. b. }). }\n",
          "Die Lücke #(c) steht für einen Typ, ihr Code ist aber eine Liste" },
        { "F || (c | Text) -> Code { ergo #code { x | #(c) = 1. }. }\nAusführen || () { #einfügen F(\"\"). }\n",
          "Der Wert der Lücke #(c) ist leer." },
        { "F || (c | Code) -> Code { ergo #code { #(c) *z = 1. }. }\nAusführen || () { #einfügen F(#code { a. b. }). }\n",
          "Für eine Liste steht sie allein, mit einem Punkt dahinter." },
        { "Ausführen || () { x |= #einfügen #code { []G32 }. }\n",
          "Ausdruck erwartet" },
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
    char text[256]; // und ihr Text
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
    BIS_text_t datei = spf_stelle_datei(&meldung->spanne.von);
    snprintf(m->pfad, sizeof(m->pfad), "%.*s", (int)datei.größe, datei.größe > 0 ? datei.daten : "");
    BIS_text_t text = meldung->fehler->text;
    snprintf(m->text, sizeof(m->text), "%.*s", (int)text.größe, text.größe > 0 ? text.daten : "");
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

// Den Rest des Programms erreicht `Code` nur über das, was beim Erstellen läuft
Prüfung_Ergebnis
einfügen_prüfer_code_laufzeit_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const char* const fälle[] = {
        "Ausführen || () { x | Code = #code { 3 }. }\n",
        "Ausführen || () { x | Code. }\n",
        "g | Code = #code { 3 }.\nAusführen || () { }\n",
        "S || schablone { c | [2]Code. }\nAusführen || () { s | S. }\n",
        "B || (n | Text) -> Code { ergo #code { #(n) }. }\nAusführen || () { B(\"a\"). }\n",
        "F || (x | ?T) { }\nAusführen || () { F(#code { 3 }). }\n",
        "Ausführen || () { #code { 3 }. }\n",
    };
    static const char* const datei = "e/qs_code_laufzeit.sss";
    BIS_betriebssystem_t bs = bis_bs();
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        QS_einfügen_meldungen_t m = qs_einfügen_bauen(bs, datei, fälle[i]);
        if (m.fehler == 0 || strstr(m.text, "Code gibt es nur beim Erstellen") == NULL)
        {
            printf("\n  Fall %d: %s\n", (int)i, m.text);
            TEST_ANNAHME(false, "Code kommt ins fertige Programm");
        }
    }
    QS_einfügen_meldungen_t m = qs_einfügen_bauen(bs, datei,
        "B || (n | Text) -> Code { ergo #code { #(n) }. }\nAusführen || () { x |= #einfügen B(\"1\"). }\n");
    TEST_ANNAHME_GL_G32(0, m.fehler, "nur beim Erstellen gerufen");
    bis_bs_datei_löschen(&bs, bis_text((char*)datei));
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_rumpf_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    TEST_ANNAHME(qs_einfügen_läuft(
        "Ersteller || #import \"std/ersteller.sss\".\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Lies || (s | *Selbst/Symbol) -> Text\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Text(). } /Nichts => { ergo \"-\". } }\n"
        "}\n"
        "Knoten || (s | *Selbst/Symbol) -> Ersteller/Knotenkennung\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k. } /Nichts => { } }\n"
        "    unerreichbar.\n"
        "}\n"
        "CodeVon || (s | *Selbst/Symbol) -> Code\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Code(). } /Nichts => { ergo #code { }. } }\n"
        "}\n"
        "\n"
        "Plus || (a, b | G32) -> G32 { ergo a + b. }\n"
        "LÄNGE || Lies(Selbst/Info(Plus))/länge.\n"
        "Anders || (a, b | G32) -> G32 { #einfügen CodeVon(Selbst/Info(Plus)). ergo 0. }\n"
        "Teil || () -> Code\n"
        "{\n"
        "    ergo Knoten(Selbst/Info(Plus))/Kinder()[0]/Kinder()[0]/Code().\n"
        "}\n"
        "#wenn Lies(Selbst/Info(Plus)) == \"{ ergo a + b. }\" { GELESEN || wahr. } sonst { GELESEN || unwahr. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a, b | G32 = 20.\n"
        "    annahme(LÄNGE == 15 ∧ GELESEN).\n"
        "    annahme(Anders(3; 4) == 7).\n"
        "    annahme((#einfügen Teil()) * 2 == 80).\n"
        "    ergo 0.\n"
        "}\n"), "in Konstanten, #wenn und hinter #einfügen");

    static const char* const datei = "e/qs_code_laufzeit.sss";
    BIS_betriebssystem_t bs = bis_bs();
    QS_einfügen_meldungen_t m = qs_einfügen_bauen(bs, datei,
        "Ersteller || #import \"std/ersteller.sss\".\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Lies || (s | *Selbst/Symbol) -> Text\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Text(). } /Nichts => { ergo \"-\". } }\n"
        "}\n"
        "Knoten || (s | *Selbst/Symbol) -> Ersteller/Knotenkennung\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k. } /Nichts => { } }\n"
        "    unerreichbar.\n"
        "}\n"
        "CodeVon || (s | *Selbst/Symbol) -> Code\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Code(). } /Nichts => { ergo #code { }. } }\n"
        "}\n"
        "\n"
        "Tier || vertrag { Laut || (*ego) -> G32. Art || (*ego) -> G32 { ergo 1. } }\n"
        "Hund || schablone { a | G32. }\n"
        "impl Tier für Hund { Laut || (*ego) -> G32 { ergo ego/a. } }\n"
        "impl Hund { Doppelt || (*ego) -> G32 { ergo ego/a * 2. } }\n"
        "Kiste[T] || schablone { x | T. }\n"
        "impl[T] Kiste[T] { Erstes || (*ego) -> T { ergo ego/x. } }\n"
        "Plus || (a, b | G32) -> G32\n"
        "{\n"
        "    ## bleibt beim Lesen stehen\n"
        "    s |= a + b.\n"
        "    ergo s.\n"
        "}\n"
        "Leer || () { }\n"
        "#einfügen \"Erzeugt || (a | G32) -> G32 { ergo a + 1. }\".\n"
        "#wenn wahr { Bedingt || () -> G32 { #wenn unwahr { ergo 1. } sonst { ergo 2. } } }\n"
        "Rechenart || typ = (G32) -> G32.\n"
        "Prüfe || () -> Bool\n"
        "{\n"
        "    annahme(Lies(Selbst/Info(Hund/Laut)) == \"{ ergo ego/a. }\").\n"
        "    annahme(Lies(Selbst/Info(Hund/Doppelt)) == \"{ ergo ego/a * 2. }\").\n"
        "    annahme(Lies(Selbst/Info(Hund/Art)) == \"{ ergo 1. }\").\n"
        "    annahme(Lies(Selbst/Info(Kiste[G32]/Erstes)) == \"{ ergo ego/x. }\").\n"
        "    annahme(Lies(Selbst/Info(Leer)) == \"{ }\").\n"
        "    annahme(Lies(Selbst/Info(Erzeugt)) == \"{ ergo a + 1. }\").\n"
        "    annahme(Lies(Selbst/Info(Bedingt)) == \"{ #wenn unwahr { ergo 1. } sonst { ergo 2. } }\").\n"
        "    annahme(Lies(Selbst/Info(Ausführen)) == \"{ }\").\n"
        "    ## Dort steht keiner\n"
        "    annahme(Lies(Selbst/Info(Hund)) == \"-\").\n"
        "    annahme(Lies(Selbst/Info(Rechenart)) == \"-\").\n"
        "    weiche Selbst/Info(Tier)/art\n"
        "    {\n"
        "        /Vertrag(v) =>\n"
        "        {\n"
        "            annahme(Lies(v/methoden[0]/signatur) == \"-\").\n"
        "            annahme(Lies(v/methoden[1]/signatur) == \"{ ergo 1. }\").\n"
        "        }\n"
        "        sonst => { annahme(unwahr). }\n"
        "    }\n"
        "    weiche Ersteller/Rumpf(Selbst/Info(Plus))\n"
        "    {\n"
        "        /Etwas(k) =>\n"
        "        {\n"
        "            weiche k/Art() { /AnweisungBlock => { } sonst => { annahme(unwahr). } }\n"
        "            annahme(k/Kinder()/länge == 2 ∧ k/Kinder()[1]/Code()/Knoten()/Text() == \"ergo s.\\n\").\n"
        "            annahme(k/Spanne()/zeile == 24 ∧ k/Spanne()/spalte == 1 ∧ k/Spanne()/end_zeile == 28).\n"
        "            annahme(k/Spanne()/datei == \"e/qs_code_laufzeit.sss\").\n"
        "            weiche k/Typ() { /Etwas(*) => { annahme(unwahr). } /Nichts => { } }\n"
        "            weiche k/Eltern()\n"
        "            {\n"
        "                /Etwas(r) => { weiche r/Eltern() { /Etwas(d) => { annahme(d/Name() == \"Plus\"). } /Nichts => { annahme(unwahr). } } }\n"
        "                /Nichts => { annahme(unwahr). }\n"
        "            }\n"
        "            ## Dieselbe Routine hat dieselben Knoten\n"
        "            annahme(Knoten(Selbst/Info(Plus))/kennung == k/kennung).\n"
        "        }\n"
        "        /Nichts => { annahme(unwahr). }\n"
        "    }\n"
        "    ergo wahr.\n"
        "}\n"
        "GUT || #! Prüfe().\n"
        "Ausführen || () { }\n");
    if (m.fehler != 0)
    {
        printf("\n  %s\n", m.text);
        TEST_ANNAHME(false, "Rümpfe in »#!«");
    }

    static const struct { const char* quelle; const char* teil; } fälle[] = {
        { "Ausführen || () { t |= Lies(Selbst/Info(F)). }\n",
          "Den Rumpf einer Routine gibt es nur beim Erstellen" },
        { "Ausführen || () { k |= Ersteller/Rumpf(Selbst/Info(F)). }\n",
          "Den Rumpf einer Routine gibt es nur beim Erstellen" },
        { "G || () -> Text { s | Selbst/Symbol = *Selbst/Info(F). ergo Lies(&s). }\n"
          "X || #! G().\n"
          "Ausführen || () { }\n",
          "keine Kopie davon" },
        { "G || () -> Bool { ergo Knoten(Selbst/Info(F))/Ersetze(\"{ }\"). }\n"
          "X || #! G().\n"
          "Ausführen || () { }\n",
          "lassen sich nur lesen" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        char quelle[4096];
        snprintf(quelle, sizeof(quelle), "%s%s",
            "Ersteller || #import \"std/ersteller.sss\".\n"
            "Selbst || #import \"std/selbst.sss\".\n"
            "Lies || (s | *Selbst/Symbol) -> Text\n"
            "{\n"
            "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Text(). } /Nichts => { ergo \"-\". } }\n"
            "}\n"
            "Knoten || (s | *Selbst/Symbol) -> Ersteller/Knotenkennung\n"
        "{\n"
        "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k. } /Nichts => { } }\n"
        "    unerreichbar.\n"
        "}\n"
        "CodeVon || (s | *Selbst/Symbol) -> Code\n"
            "{\n"
            "    weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Code(). } /Nichts => { ergo #code { }. } }\n"
            "}\n"
            "F || () { }\n", fälle[i].quelle);
        m = qs_einfügen_bauen(bs, datei, quelle);
        if (m.fehler == 0 || strstr(m.text, fälle[i].teil) == NULL)
        {
            printf("\n  Fall %d: %s\n", (int)i, m.text);
            TEST_ANNAHME(false, "Diagnose fehlt");
        }
    }
    bis_bs_datei_löschen(&bs, bis_text((char*)datei));
    return prüfung_ergebnis_erfolg();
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
    m = qs_einfügen_bauen(bs, datei, "K || 2 * #einfügen \"fehlt\".\nAusführen || () { x |= K + 1. }\n");
    TEST_ANNAHME_GL_G32(1, m.fehler, "in der Konstante ein Fehler");
    TEST_ANNAHME(strcmp(m.pfad, "e/qs_einfügen/.sss/haupt/haupt_1_10.sss") == 0, "auch der zeigt in die Datei");
    m = qs_einfügen_bauen(bs, datei, "K || #einfügen K.\nQ || K + 1.\nAusführen || () { }\n");
    TEST_ANNAHME_GL_G32(1, m.fehler, "ein Zyklus, eine Meldung");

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
    d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///e/qs_einfügen_editor2.sss",
        "K || 2 * #einfügen \"3 4\".\nAusführen || ()\n{\n    x |= 1 + #einfügen \"fehlt\".\n}\n");
    TEST_ANNAHME_IST_NICHT_NULL(d, "Diagnosen in Ausdrücken");
    TEST_ANNAHME_GL_G32(2, (g32)bis_json_feld_anzahl(d), "zwei Meldungen");
    for (g32 i = 0; i < 2; ++i)
    {
        von = bis_json_objekt_feld(bis_json_objekt_feld(bis_json_feld_element(d, i), "range"), "start");
        g32 zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(von, "line"), -1);
        g32 spalte = (g32)bis_json_ganz_wert(bis_json_objekt_feld(von, "character"), -1);
        TEST_ANNAHME((zeile == 0 && spalte == 9) || (zeile == 3 && spalte == 13), "am #einfügen im Ausdruck");
    }
    // Namen in `#code` gelten erst an der Einfügestelle, die in einer Lücke sofort
    d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///e/qs_einfügen_editor3.sss",
        "B || (n | Text) -> Code\n{\n    ergo #code { fremd_hier = #(n) + #(fehlt). }.\n}\nAusführen || () { }\n");
    TEST_ANNAHME_IST_NICHT_NULL(d, "Diagnosen in #code");
    TEST_ANNAHME_GL_G32(1, (g32)bis_json_feld_anzahl(d), "nur der Name in der Lücke");
    von = bis_json_objekt_feld(bis_json_objekt_feld(bis_json_feld_element(d, 0), "range"), "start");
    TEST_ANNAHME_GL_G32(2, (g32)bis_json_ganz_wert(bis_json_objekt_feld(von, "line"), -1), "an der Lücke");
    TEST_ANNAHME(!bis_bs_verzeichnis_löschen("e/.sss"), "der Editor schreibt nichts");
    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_knoten_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    // Der Import muss dafür nirgends genannt sein, und `Code` auch nicht
    static const char* importe[] = {
        "#import \"std/ersteller.sss\".\n", "Ersteller || #import \"std/ersteller.sss\".\n" };
    for (g32 i = 0; i < 2; ++i)
    {
        char quelle[4096];
        snprintf(quelle, sizeof(quelle), "%s%s", importe[i],
            "VORRAT || #code { a += 1. b += 10. }\n"
            "#wenn VORRAT/Knoten()/Kinder()/länge == 2 { ZWEI || 2. } sonst { ZWEI || 9. }\n"
            "Zweite || (c | Code) -> Code { ergo c/Knoten()/Kinder()[1]/Code(). }\n"
            "Teil || (w | ?T) -> G32 { a, b | G32 = 0. #wenn T == G32 { #einfügen VORRAT/Knoten()/Kinder()[0]/Code(). } sonst { #einfügen Zweite(VORRAT). } ergo a + b. }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "  a, b | G32 = 0.\n"
            "  #einfügen Zweite(#code { a += 1. b += 10. }).\n"
            "  annahme(a == 0). annahme(b == 10). annahme(ZWEI == 2).\n"
            "  annahme((#einfügen (#code { 1 + 2 * 3 })/Knoten()/Kinder()[1]/Code()) == 6).\n"
            "  annahme(Teil(G32(1)) == 1). annahme(Teil(\"x\") == 10).\n"
            "  ergo 0.\n"
            "}\n");
        TEST_ANNAHME(qs_einfügen_läuft(quelle), i == 0 ? "Import ohne Namen" : "Import mit Namen");
    }

    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/ersteller.sss\".\n"
        "Rechenart || typ = (G32) -> G32.\n"
        "Prüfe || () -> Bool\n"
        "{\n"
        "  c | Code = #code\n"
        "  {\n"
        "    x | G32 = 1 + y.\n"
        "    Tu(x; \"ä\").\n"
        "  }.\n"
        "  w |= c/Knoten().\n"
        "  weiche w/Art() { /Datei => { } sonst => { ergo unwahr. } }\n"
        "  wenn w/kennung != c/Knoten()/kennung { ergo unwahr. }\n"
        "  weiche w/Eltern() { /Etwas(*) => { ergo unwahr. } /Nichts => { } }\n"
        "  k |= w/Kinder().\n"
        "  wenn k/länge != 2 ∨ k[1]/Text() != »Tu(x; \"ä\")« { ergo unwahr. }\n"
        "  weiche k[0]/Art() { /AnweisungDeklaration => { } sonst => { ergo unwahr. } }\n"
        "  weiche k[1]/Eltern() { /Etwas(e) => { wenn e/kennung != w/kennung { ergo unwahr. } } /Nichts => { ergo unwahr. } }\n"
        "  wenn k[0]/Name() != »x« ∨ k[0]/Spanne()/zeile != 1 ∨ k[1]/Spanne()/zeile != 2 { ergo unwahr. }\n"
        "  wenn k[0]/Spanne()/datei != »<code>« { ergo unwahr. }\n"
        "  weiche k[0]/Typ() { /Etwas(*) => { ergo unwahr. } /Nichts => { } }\n"
        "  weiche k[0]/Bezug() { /Etwas(*) => { ergo unwahr. } /Nichts => { } }\n"
        "  leer | Code = #code { }.\n"
        "  wenn leer/Knoten()/Kinder()/länge != 0 { ergo unwahr. }\n"
        "  ## Ein Ausdruck und ein Typ sind selbst die Wurzel\n"
        "  weiche (#code { a + b })/Knoten()/Art() { /AusdruckBinär => { } sonst => { ergo unwahr. } }\n"
        "  weiche (#code { []G32 })/Knoten()/Art() { /AusdruckBinär => { ergo unwahr. } sonst => { } }\n"
        "  ergo c/Knoten()/Code()/Knoten()/kennung == w/kennung.\n"
        "}\n"
        "GUT || Prüfe().\n"
        "Ausführen || () -> G32 { annahme(GUT). ergo 0. }\n"), "Art, Name, Text, Spanne, Eltern, Kinder");

    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/ersteller.sss\".\n"
        "Binär || (c | Code; zeichen | Text) -> Bool\n"
        "{\n"
        "  weiche c/Knoten()/Art() { /AusdruckBinär => { } sonst => { ergo unwahr. } }\n"
        "  ergo c/Knoten()/Zeichen() == zeichen.\n"
        "}\n"
        "Unär || (c | Code; zeichen | Text) -> Bool\n"
        "{\n"
        "  weiche c/Knoten()/Art() { /AusdruckUnär => { } sonst => { ergo unwahr. } }\n"
        "  ergo c/Knoten()/Zeichen() == zeichen.\n"
        "}\n"
        "RECHNEN || Binär(#code { a + b }; »+«) ∧ Binär(#code { a - b }; »-«) ∧ Binär(#code { a * b }; »*«) ∧\n"
        "  Binär(#code { a : b }; »:«) ∧ Binär(#code { a % b }; »%«) ∧ Binär(#code { a +% b }; »+%«) ∧\n"
        "  Binär(#code { a -% b }; »-%«) ∧ Binär(#code { a *% b }; »*%«) ∧ Binär(#code { a <| b }; »<|«) ∧\n"
        "  Binär(#code { a |> b }; »|>«).\n"
        "VERGLEICHEN || Binär(#code { a == b }; »==«) ∧ Binär(#code { a != b }; »!=«) ∧ Binär(#code { a < b }; »<«) ∧\n"
        "  Binär(#code { a <= b }; »<=«) ∧ Binär(#code { a > b }; »>«) ∧ Binär(#code { a >= b }; »>=«) ∧\n"
        "  Binär(#code { a ∧ b }; »∧«) ∧ Binär(#code { a ∨ b }; »∨«).\n"
        "EINSTELLIG || Unär(#code { -a }; »-«) ∧ Unär(#code { ¬a }; »¬«) ∧ Unär(#code { ~a }; »~«) ∧\n"
        "  Unär(#code { &a }; »&«) ∧ Unär(#code { *a }; »*«).\n"
        "Zuweisungen || () -> Bool\n"
        "{\n"
        "  k |= (#code { a = 1. a += 1. a -= 1. a *= 1. a := 1. a %= 1. a |= 1. F(a). })/Knoten()/Kinder().\n"
        "  soll | [8]Text = { »=«; »+=«; »-=«; »*=«; »:=«; »%=«; »«; »« }.\n"
        "  für i | 0..8 { wenn k[i]/Zeichen() != soll[i] { ergo unwahr. } }\n"
        "  ## Wer keines hat: die Datei, ein Name, eine Klammer\n"
        "  ergo (#code { a. })/Knoten()/Zeichen() == »« ∧ (#code { a })/Knoten()/Zeichen() == »« ∧\n"
        "    (#code { (a + b) })/Knoten()/Zeichen() == »«.\n"
        "}\n"
        "ZUWEISEN || Zuweisungen().\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  annahme(RECHNEN). annahme(VERGLEICHEN). annahme(EINSTELLIG). annahme(ZUWEISEN).\n"
        "  ergo 0.\n"
        "}\n"), "Zeichen");
    return prüfung_ergebnis_erfolg();
}

// Der Text von `Code()` für das Kind `pfad` (Ziffern) von `code`
static w32
qs_knoten_code_ist(const char* code, const char* pfad, const char* erwartet)
{
    char schritte[256] = "";
    for (const char* p = pfad; *p != '\0'; ++p)
    {
        g64 n = (g64)strlen(schritte);
        snprintf(schritte + n, sizeof(schritte) - (size_t)n, "/Kinder()[%c]", *p);
    }
    char quelle[2048];
    snprintf(quelle, sizeof(quelle),
        "#import \"std/ersteller.sss\".\n"
        "TEXT || (#code { %s\n })/Knoten()%s/Code()/Knoten()/Text().\n"
        "Ausführen || () -> G32 { annahme(TEXT == »%s«). ergo 0. }\n", code, schritte, erwartet);
    w32 gelungen = qs_einfügen_läuft(quelle);
    if (!gelungen)
    {
        printf("\n  %s [%s] ergibt nicht »%s«\n", code, pfad, erwartet);
    }
    return gelungen;
}

Prüfung_Ergebnis
einfügen_prüfer_knoten_code_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    static const struct { const char* code; const char* pfad; const char* erwartet; } fälle[] = {
        { "x | G32 = 1. y = 2.", "0", "x | G32 = 1.\\n" },
        { "x | G32 = 1. y = 2 ## hinten\n .", "1", "y = 2 ## hinten\\n .\\n" },
        { "ergo a; b.", "0", "ergo a; b.\\n" },
        { "f(1) ##( . ##) .", "0", "f(1) ##( . ##) .\\n" },
        { "final f(1) ##( . ##) .", "00", "f(1).\\n" },
        { "{ f(1). 3 }", "0", "{ f(1). 3 }\\n" },
        { "wenn a { x = 1. } sonst { y = 2. }", "0", "wenn a { x = 1. } sonst { y = 2. }\\n" },
        { "wenn a { x = 1. } sonst { y = 2. }", "02", "{ y = 2. }\\n" },
        { "wenn a { x = 1. } sonst { y = 2. }", "020", "wahr" },
        { "#wenn A { x = 1. } sonst #wenn B { y = 2. }", "0", "#wenn A { x = 1. } sonst #wenn B { y = 2. }\\n" },
        { "#annahme A == 1 \"nein\".", "0", "#annahme A == 1 \"nein\".\\n" },
        { "#einfügen B(1).", "0", "#einfügen B(1).\\n" },
        { "#lokal #marke gut A || schablone { a | G32. }", "0", "#lokal #marke gut A || schablone { a | G32. }\\n" },
        { "F || (a, b | *G32; c |= 3) -> G32 { ergo c. }", "00", "F || (a, b | *G32; c |= 3) -> G32 { ergo c. }\\n" },
        { "F || (a, b | *G32; c |= 3) -> G32 { ergo c. }", "0011", "b | *G32.\\n" },
        { "F || (a, b | *G32; c |= 3) -> G32 { ergo c. }", "0012", "c |= 3.\\n" },
        { "impl P { F || (*ego) -> G32 { ergo 1. } }", "00", "impl P { F || (*ego) -> G32 { ergo 1. } }\\n" },
        { "fremd C { len || (x | C_Int) -> C_Int = \"strlen\". nix || (). }", "0",
          "fremd C { len || (x | C_Int) -> C_Int = \"strlen\". }\\n" },
        { "fremd C { len || (x | C_Int) -> C_Int = \"strlen\". nix || (). }", "1", "fremd C { nix || (). }\\n" },
        // Mitglieder, die keine Anweisung sind (sss-insv)
        { "mit b | B. x | G32.", "0", "mit b | B.\\n" },
        { "mit b | B = { /tief = 1 }. x | G32.", "0", "mit b | B = { /tief = 1 }.\\n" },
        { "mit b | L[G32] = v { b/F(). }", "0", "mit b | L[G32] = v { b/F(). }\\n" },
        { "mit b |= v { b/F(). }", "0", "mit b |= v { b/F(). }\\n" },
        { "#marke gut, neu a, c | G32 = 1. x | G32.", "0", "#marke gut, neu a, c | G32 = 1.\\n" },
        { "#marke gut mit b | B.", "0", "#marke gut mit b | B.\\n" },
        { "#marke gut mit b | B.", "00", "#marke gut mit b | B.\\n" },
        { "Leer. Drei | { a | G32. b | B. }. Vier | G32.", "1", "Drei | { a | G32. b | B. }.\\n" },
        { "#marke gut Drei | { a | G32. #marke alt c | G32. }", "0", "#marke gut Drei | { a | G32. #marke alt c | G32. }\\n" },
        { "Drei | { a | G32. #marke alt c | G32. }.", "002", "#marke alt c | G32.\\n" },
        { "#marke gut Leer. #marke gut Rot = 3.", "0", "#marke gut Leer.\\n" },
        { "#marke gut Leer. #marke gut Rot = 3.", "1", "#marke gut Rot = 3.\\n" },
        { "#wenn A { mit b | B. Drei | { a | G32. }. }", "0", "#wenn A { mit b | B. Drei | { a | G32. }. }\\n" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        TEST_ANNAHME(qs_knoten_code_ist(fälle[i].code, fälle[i].pfad, fälle[i].erwartet), "Text von Code()");
    }

    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/ersteller.sss\".\n"
        "B || schablone { tief | G32. }\n"
        "Feld || (name | Text; was | Code) -> Code { ergo #code { #marke gut #(name) | #(was). }. }\n"
        "Fall || (name | Text; felder | Code) -> Code { ergo #code { #(name) | { #(felder). z | G32. }. }. }\n"
        "Mit || (name, was | Text) -> Code { ergo #code { mit #(name) | #(was). }. }\n"
        "FELDER || #code { #(Feld(\"a\"; #code { G32 })). #(Mit(\"b\"; \"B\")). }\n"
        "Neu || schablone { #einfügen FELDER. }\n"
        "Wahl || variante { Leer. #einfügen Fall(\"Drei\"; #code { x | G32. #marke gut y | G32. }). }\n"
        "ZAHL || FELDER/Knoten()/Kinder()/länge.\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  n | Neu. n/tief = 3. n/a = 4. annahme(n/b/tief + n/a == 7). annahme(ZAHL == 2).\n"
        "  w | Wahl = /Drei { /x = 1; /y = 2; /z = 3 }.\n"
        "  weiche w { /Drei { /x; /y; /z } => { annahme(x + y + z == 6). } sonst => { unerreichbar. } }\n"
        "  ergo 0.\n"
        "}\n"), "Felder und Einträge aus #code mit Lücken");

    // Derselbe Weg über `Code()` eines Felds
    TEST_ANNAHME(qs_einfügen_läuft(
        "#import \"std/ersteller.sss\".\n"
        "B || schablone { tief | G32. }\n"
        "ALT || #code { A || schablone { #marke gut a | G32. mit b | B. } }\n"
        "Feld || (i | N64) -> Code { ergo ALT/Knoten()/Kinder()[0]/Kinder()[0]/Kinder()[i]/Code(). }\n"
        "Neu || schablone { #einfügen Feld(2). #einfügen Feld(1). }\n"
        "Ausführen || () -> G32 { n | Neu. n/tief = 3. n/a = 4. annahme(n/b/tief + n/a == 7). ergo 0. }\n"),
        "Felder in eine andere Schablone");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
einfügen_prüfer_knoten_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Einfügen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    static const struct { const char* rumpf; const char* teil; } fälle[] = {
        { "ok |= (#code { a. })/Knoten()/Kinder()[0]/Ersetze(\"b\"). ergo #code { }.", "Knoten von Code lassen sich nur lesen" },
        { "t | Text = \"a b\". c | Code = #code { x = #(t). }. ergo c/Knoten()/Code().", "Dieser Code lässt sich nicht lesen" },
        { "k | Knotenkennung = { /kennung = 0 }. ergo k/Code().", "verweist auf keinen Knoten" },
        { "k | Knotenkennung = { /kennung = 4611686022722355201 }. ergo k/Code().", "gehört zu Code aus einem anderen Lauf" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char quelle[1024];
        snprintf(quelle, sizeof(quelle),
            "#import \"std/ersteller.sss\".\nB || () -> Code { %s }\nAusführen || () { #einfügen B(). }\n", fälle[i].rumpf);
        if (!qs_bedingt_meldet(bis_bs(), false, quelle, fälle[i].teil))
        {
            printf("\n  Fall %d: »%s« fehlt\n", i, fälle[i].teil);
            TEST_ANNAHME(false, "Diagnose fehlt");
        }
    }
    return prüfung_ergebnis_erfolg();
}
