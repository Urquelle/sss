// Prüfungen für reservierte Namen (sss-n7u, sss-696). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "namen_prüfungen.h"
#include "spf/schlüsselwörter.h"

// Alle Wörter, die nicht nur hinter '#' Schlüsselwörter sind
static const char* const namen_wörter[] = {
#define X(NAME, WORT, KATEGORIE, DIREKTIVE) (KATEGORIE) != SPF_WORT_NUR_DIREKTIVE ? WORT : NULL,
    SPF_SCHLÜSSELWÖRTER(X)
#undef X
};
#define NAMEN_WÖRTER_ANZAHL (sizeof(namen_wörter) / sizeof(namen_wörter[0]))

// `muster` mit `vorsatz` und `wort` an jeder Stelle '$'
static const char*
namen_einsetzen(char* ziel, size_t größe, const char* muster, const char* vorsatz, const char* wort)
{
    size_t n = 0;
    for (const char* m = muster; *m != '\0' && n + 1 < größe; ++m)
    {
        if (*m == '$')
        {
            n += (size_t)snprintf(ziel + n, größe - n, "%s%s", vorsatz, wort);
        }
        else
        {
            ziel[n++] = *m;
        }
    }
    ziel[n < größe ? n : größe - 1] = '\0';
    return ziel;
}

static void
namen_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Namen_Prüfer* prüfer,
    BIS_text_t name,
    Namen_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Namen_Prüfer
namen_prüfer(void)
{
    Namen_Prüfer erg = {0};
    return erg;
}

void
namen_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer, FILE* ausgabe)
{
    namen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Reservierte Namen & '@'-Form"), namen_prüfer_reserviert_prüfen, ausgabe);
    namen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Alle Schlüsselwörter: frei nur mit '@', hinter '/' immer"),
        namen_prüfer_schlüsselwörter_prüfen, ausgabe);
    namen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("»mit« auf Typen & geerbte Verträge: Diagnosen"),
        namen_prüfer_mit_diagnosen_prüfen, ausgabe);
}

Prüfung_Ergebnis
namen_prüfer_reserviert_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const fälle[] = {
        "R || () { nichts | G32 = 5. }",
        "R || () { wahr |= 5. }",
        "unwahr | G32 = 5.",
        "R || (nichts | G32) { }",
        "nichts || () { }",
        "Z || () -> (G32; G32) { ergo 1; 2. }\nR || () { a; nichts |= Z(). }",
        "R || () { für wahr | 0..2 { } }",
        "R || () { weiche 3 { nichts => { } } }",
        "R || () { weiche 3 { x als unwahr => { } sonst => { } } }",
        "V || variante { A | { x | G32. }. }\nR || (v | V) { weiche v { /A { /nichts } => { } } }",
        "V || variante { A | { wert | G32. }. }\nR || (v | V) { weiche v { /A { /wert } => { } } }",
        // Zuweisung ohne '@', auch an ein Feld, das `mit` hereinholt
        "R || () { @wert | G32 = 5. wert = 6. }",
        "R || () { @raus | G32 = 5. raus += 6. }",
        "S || schablone { wert | G32. }\nR || (s | *S) { mit s. wert = 6. }",
        "R || () { a, weiter | G32. }",
        "R || () { mit wert | G32 = 5 { } }",
        "R || (a | G32; mit | G32) { }",
        "R || (?wert | typ) { }",
        "#parameter (wert | G32 = 3).",
        "fremd C { weiche || (x | G32) -> G32. }",
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i], "ist reserviert"), "Reservierter Name nicht gemeldet");
    }
    TEST_ANNAHME(qs_fremd_meldet(bs, "R || () -> G32 { ergo @nichts. }", "Unbekannter Bezeichner"),
        "'@nichts' ohne Deklaration muss unbekannt sein");

    // Mit '@' ist der Name erlaubt; das Wort ohne '@' bleibt das Literal
    const char* escape =
        "S || schablone { @nichts | G32. }\n"
        "F || (@wahr | G32; @unwahr | G32) -> G32 { ergo @wahr + @unwahr. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  @nichts | G32 = 5.\n"
        "  annahme(@nichts == 5).\n"
        "  annahme(F(2; 3) == 5).\n"
        "  @wahr | Bool = unwahr.\n"
        "  annahme(¬@wahr ∧ wahr).\n"
        "  s | S. s/@nichts = 7.\n"
        "  annahme(s/@nichts == 7).\n"
        "  ergo 0.\n"
        "}\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_namen.sss"), bis_text((char*)escape), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
namen_prüfer_schlüsselwörter_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    char quelle[1024];

    // Frei stehende Namen: ohne '@' ein Fehler, mit '@' erlaubt
    static const char* const frei[] = {
        "R || () -> G32 { $ | G32 = 5. ergo 0. }",
        "R || () -> G32 { $ |= 5. ergo 0. }",
        "$ | G32 = 5.",
        "$ || 5.",
        "$ || () -> G32 { ergo 5. }",
        "$ || schablone { x | G32. }",
        "$[T] || schablone { x | T. }",
        "S[$] || schablone { x | $. }",
        "R || ($ | G32) -> G32 { ergo 0. }",
        "R || (a | G32; $ | G32) -> G32 { ergo a. }",
        "Z || () -> (G32; G32) { ergo 1; 2. }\nR || () -> G32 { $; b |= Z(). ergo b. }",
        "R || () -> G32 { für $ | 0..2 { } ergo 0. }",
        "R || () -> G32 { weiche 3 { 3 als $ => { } sonst => { } } ergo 0. }",
    };
    for (size_t i = 0; i < sizeof(frei) / sizeof(frei[0]); ++i)
    {
        for (size_t w = 0; w < NAMEN_WÖRTER_ANZAHL; ++w)
        {
            const char* wort = namen_wörter[w];
            w32 ist_parameter = strstr(frei[i], "$ | G32)") != NULL;
            if (wort == NULL)
            {
                continue;
            }
            // `ego` benennt auch den Empfänger mit ausdrücklichem Typ
            w32 erlaubt = ist_parameter && strcmp(wort, SCHLÜSSELWORT_EGO) == 0;
            namen_einsetzen(quelle, sizeof(quelle), frei[i], "", wort);
            w32 richtig = qs_fremd_meldet(bs, quelle, erlaubt ? NULL : "ist reserviert");
            if (richtig)
            {
                namen_einsetzen(quelle, sizeof(quelle), frei[i], "@", wort);
                richtig = qs_fremd_meldet(bs, quelle, NULL);
            }
            if (!richtig)
            {
                fprintf(stderr, "\n  falsch beurteilt: %s\n", quelle);
            }
            TEST_ANNAHME(richtig, "Freier Name: nur mit '@'");
        }
    }

    // Hinter '/': Felder, Methoden, Fälle und benannte Rückgaben tragen jedes Wort
    static const char* const hinter_schrägstrich =
        "S || schablone { a | G32. $ | G32. }\n"
        "M || schablone { a | G32. }\n"
        "impl M { $ || (*ego) -> G32 { ergo ego/a. } }\n"
        "V || variante { $. Anders. }\n"
        "N || variante { A | { $ | G32. }. B. }\n"
        "Z || () -> ($ | G32; b | G32) { ergo 5; 6. }\n"
        "R || () -> G32\n"
        "{\n"
        "  s | S = { /a = 1; /$ = 5 }. s/$ += 1. s/$ = (s/$ + 1). zgr |= &s. zgr/$ = 3.\n"
        "  m | M. v | V = /$. n | N = /A { /$ = 4 }.\n"
        "  weiche v { /$ => { } sonst => { } }\n"
        "  weiche n { /A { /$ = x } => { ergo x + m/$(). } sonst => { } }\n"
        "  ergo s/$ + m/$().\n"
        "}\n";
    for (size_t w = 0; w < NAMEN_WÖRTER_ANZAHL; ++w)
    {
        if (namen_wörter[w] == NULL)
        {
            continue;
        }
        namen_einsetzen(quelle, sizeof(quelle), hinter_schrägstrich, "", namen_wörter[w]);
        w32 richtig = qs_fremd_meldet(bs, quelle, NULL);
        if (!richtig)
        {
            fprintf(stderr, "\n  als Feld, Methode oder Fall abgelehnt: %s\n", namen_wörter[w]);
        }
        TEST_ANNAHME(richtig, "Hinter '/' ist jedes Wort erlaubt");
    }

    // Einbettung und Feld namens »mit« bleiben unterscheidbar; ein Name meldet genau einen Fehler
    TEST_ANNAHME(qs_fremd_meldet(bs,
        "B || schablone { x | G32. }\nS || schablone { mit b | B. mit | G32. }\n"
        "R || (s | S) -> G32 { ergo s/x + s/mit. }", NULL), "Einbettung neben einem Feld »mit«");
    TEST_ANNAHME(qs_fremd_meldet(bs, "R || (s | G32; mit | G32) { }", "ist reserviert"), "Parameter »mit«");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
namen_prüfer_mit_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
#define QS_FARBE "Farbe || variante { Rot. Grün. }\n"
#define QS_AB "A || schablone { x | G32. }\nB || schablone { y | G32. }\n"
    static const char* const fälle[][2] = {
        // Ein bloßer Name im Muster bände eine Variable
        { QS_FARBE "mit Farbe.\nR || (f | Farbe) -> G32 { ergo weiche f { Rot => 1. sonst => 2. }. }", "»/Rot«" },
        { QS_FARBE "R || (f | Farbe) -> G32 { mit Farbe. ergo weiche f { Grün => 1. sonst => 2. }. }", "»/Grün«" },
        // ohne »mit« bindet er wie bisher
        { QS_FARBE "R || (f | Farbe) -> G32 { ergo weiche f { /Rot => 1. Rest => 2. }. }", NULL },
        // `Name { /x = … }` ist nur nach »mit« ein Fall mit Feldern
        { "R || () { a |= Unbekannt { /x = 1 }. }", "Unbekannter Bezeichner 'Unbekannt'" },
        { "R || () { b |= 3. a |= b { /x = 1 }. }", "Ungültiger Varianten-Konstruktor" },
        // Konflikte auf Dateiebene
        { QS_FARBE "Ampel || variante { Rot. Gelb. }\nmit Farbe. mit Ampel.", "'Rot' ist bereits sichtbar" },
        { QS_FARBE "Rot || 3.\nmit Farbe.", "'Rot' ist bereits sichtbar" },
        { QS_FARBE "Rot || 3.\nmit Farbe/{Grün}.", NULL },
        { QS_FARBE "mit Farbe/{Blau}.", "keinen Namen 'Blau'" },
        { "O[T] || variante { E | T. N. }\nmit O.", "generisch" },
        { "mit G32.", "als Typ eine Variante" },
        { QS_AB "mit A.", "weder Fälle noch" },
        { QS_AB "a | A.\nmit a.", "nur Module und Typen" },
        // Assoziiertes der Basis
        { QS_AB "impl A { N || () -> Ego { ergo { /x = 1 }. } }\nS || schablone { mit a | A. }\nR || () { s |= S/N(). }",
          "gemeint ist »A/N«" },
        { QS_AB "impl A { N || (z | *Ego) { } }\nS || schablone { mit a | A. }\nR || () { mit S. }", "weder Fälle noch" },
        { QS_AB "impl A { M | G32 = 1. }\nimpl B { M | G32 = 2. }\nS || schablone { mit a | A. mit b | B. }\n"
          "R || () -> G32 { ergo S/M. }", "mehreren eingebetteten" },
        { QS_AB "impl A { M | G32 = 1. }\nimpl B { M | G32 = 2. }\nS || schablone { mit a | A. mit b | B. }\n"
          "impl S { M | G32 = 3. }\nR || () -> G32 { ergo S/M. }", NULL },
        // Verträge, die sich nicht erben lassen
        { QS_AB "V || vertrag { K || (*ego) -> Ego. }\nimpl V für A { K || (*ego) -> Ego { ergo *ego. } }\n"
          "S || schablone { mit a | A. }\nF || (v | *?T | V) { }\nR || () { s | S. F(&s). }", "nennt »Ego« nicht nur" },
        { QS_AB "V || vertrag { K || (*ego). }\nimpl V für A { K || (*ego) { } }\nimpl V für B { K || (*ego) { } }\n"
          "S || schablone { mit a | A. mit b | B. }\nimpl S { K || (*ego) { } }\nF || (v | *?T | V) { }\n"
          "R || () { s | S. F(&s). }", "Mehrere eingebettete" },
        // Muster: das eingebettete Feld als Ganzes und eines seiner Felder
        { QS_AB "S || schablone { mit a | A. }\nR || (s | S) -> G32 { ergo weiche s { { /a; /x = 1 } => 1. _ => 2. }. }",
          "schon als Ganzes" },
        { QS_AB "S || schablone { mit a | A. z | G32. }\nR || (s | S) -> G32 { ergo weiche s { { /x = 1 } => 1. _ => 2. }. }",
          "Nicht alle Felder" },
    };
#undef QS_FARBE
#undef QS_AB
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        w32 richtig = qs_fremd_meldet(bis_bs(), fälle[i][0], fälle[i][1]);
        if (!richtig)
        {
            fprintf(stderr, "\n  erwartet »%s«:\n%s\n", fälle[i][1] != NULL ? fälle[i][1] : "keine Meldung", fälle[i][0]);
        }
        TEST_ANNAHME(richtig, "Falsche oder fehlende Meldung");
    }
    return prüfung_ergebnis_erfolg();
}
