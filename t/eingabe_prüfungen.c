#include "eingabe_prüfungen.h"

// Zeileneditor (dst/eingabe.c) und Farben der REPL (spf/repl_farben.c), beides ohne Terminal

#define T_LINKS  "\x1b[D"
#define T_RECHTS "\x1b[C"
#define T_HOCH   "\x1b[A"
#define T_RUNTER "\x1b[B"
#define T_RÜCK   "\x7f"

// Vollständig ist, was so viele Klammern schließt, wie es öffnet
static w32
qs_eingabe_vollständig(void* kontext, BIS_text_t text)
{
    (void)kontext;
    g32 tiefe = 0;
    for (g64 i = 0; i < text.größe; ++i)
    {
        tiefe += (text.daten[i] == '{') - (text.daten[i] == '}');
    }
    return tiefe == 0;
}

// Drückt alle Tasten und liefert das letzte Ereignis, das etwas bedeutet
static DST_eingabe_ereignis_e
qs_eingabe_drücken(DST_eingabe_t* e, const char* tasten)
{
    DST_eingabe_ereignis_e erg = DST_EINGABE_NICHTS;
    dst_eingabe_tasten(e, tasten, (g64)strlen(tasten));
    for (;;)
    {
        DST_eingabe_ereignis_e ereignis = dst_eingabe_schritt(e, false);
        if (ereignis == DST_EINGABE_NICHTS)
        {
            return erg;
        }
        erg = ereignis;
        if (ereignis != DST_EINGABE_GEÄNDERT)
        {
            return erg;
        }
    }
}

typedef struct QS_tasten_t
{
    const char* tasten;
    const char* text; // danach, mit '|' an der Stelle des Cursors
} QS_tasten_t;

static char qs_eingabe_stand[4096];

static const char*
qs_eingabe_zeigen(const DST_eingabe_t* e)
{
    BIS_text_t text = dst_eingabe_text(e);
    snprintf(qs_eingabe_stand, sizeof(qs_eingabe_stand), "%.*s|%s", (int)e->cursor, text.daten, text.daten + e->cursor);
    return qs_eingabe_stand;
}

// Jede Zeile beginnt mit einer leeren Eingabe
#define QS_TASTEN_PRÜFEN(e, folge) \
    for (size_t _i = 0; _i < sizeof(folge) / sizeof((folge)[0]); ++_i) \
    { \
        dst_eingabe_beginnen(&(e)); \
        qs_eingabe_drücken(&(e), (folge)[_i].tasten); \
        TEST_ANNAHME_GL_TEXT((folge)[_i].text, qs_eingabe_zeigen(&(e)), (folge)[_i].tasten); \
    }

static Prüfung_Ergebnis
eingabe_prüfer_bearbeiten_prüfen(BIS_betriebssystem_t* bs)
{
    (void)bs;
    DST_eingabe_t e;
    dst_eingabe_init(&e, qs_eingabe_vollständig, NULL);
    static const QS_tasten_t folge[] = {
        { "Größe" T_LINKS T_LINKS T_RÜCK, "Gr|ße" },
        { "a👩‍👩‍👧b" T_LINKS T_LINKS, "a|👩‍👩‍👧b" },
        { "a👍🏽" T_RÜCK, "a|" },
        { "e\xcc\x81x" T_LINKS T_LINKS "\x1b[3~", "|x" },
        { "🇩🇪🇫🇷" T_LINKS, "🇩🇪|🇫🇷" },
        { "eins zwei_2 »drei«\x1b[1;5D\x1b[1;5D", "eins |zwei_2 »drei«" },
        { "eins zwei\x01\x1b[1;5C", "eins| zwei" },
        { "eins zwei drei\x17\x17", "eins |" },
        { "eins zwei\x17\x01\x19", "zwei|eins " },
        { "eins zwei\x01\x1b" "d", "| zwei" },
        { "abc" T_LINKS "\x0b", "ab|" },
        { "abc" T_LINKS "\x15", "|c" },
        { "abc\x01\x04", "|bc" },
        { "a\tb", "a   b|" },
        { "    a\x1b[Z", "a|" },
        { "eins zwei\x1a", "eins|" },
        { "eins zwei\x1a\x1a", "|" },
        { "eins zwei\x1a\x1a\x1bz", "eins|" },
        { "eins\x1a" "x\x1bz", "x|" },
        { "a\x1b[99~\x1b[?1;2cb", "ab|" }, // unbekannte Folgen
        { "a\x1bOHb", "b|a" },
    };
    QS_TASTEN_PRÜFEN(e, folge);
    dst_eingabe_zerstören(&e);
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
eingabe_prüfer_mehrere_zeilen_prüfen(BIS_betriebssystem_t* bs)
{
    (void)bs;
    DST_eingabe_t e;
    dst_eingabe_init(&e, qs_eingabe_vollständig, NULL);
    static const QS_tasten_t folge[] = {
        { "F {\rx.\ry.", "F {\n    x.\n    y.|" },
        { "F {\rG {\rx.\r}\r}", "F {\n    G {\n        x.\n    }\n}|" },
        { "F {}" T_LINKS "\r", "F {\n    |\n}" },
        { "ab" T_LINKS "\r", "a\n|b" },
        { "ab\x1b\r" "c", "ab\nc|" },
        { "ab\nc", "ab\nc|" }, // Strg+J
        { "F {\r" T_RÜCK, "F {\n|" },
        { "F {\r}", "F {\n}|" },
        { "F {\r" T_RÜCK "}", "F {\n}|" },
        { "abcd\nx\nabcd" T_HOCH T_HOCH, "abcd|\nx\nabcd" },
        { "abcd\nx\nabcd" T_HOCH T_HOCH T_RUNTER T_RUNTER, "abcd\nx\nabcd|" },
        { "ab\ncd\x01" T_LINKS, "ab|\ncd" },
        { "ab\ncd\x1b[1;5H", "|ab\ncd" },
        { "ab\ncd\x1b[1;5H\x0b\x0b", "|cd" },
    };
    QS_TASTEN_PRÜFEN(e, folge);

    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_GEÄNDERT, qs_eingabe_drücken(&e, "F {\r"), "Offen: neue Zeile");
    TEST_ANNAHME_GL_G32(DST_EINGABE_ABGESCHICKT, qs_eingabe_drücken(&e, "}\r"), "Vollständig: abschicken");
    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_GEÄNDERT, qs_eingabe_drücken(&e, "abc" T_LINKS "\r"), "Nur am Ende abschicken");
    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_ABGESCHICKT, qs_eingabe_drücken(&e, "abc  " T_LINKS "\r"), "Leerraum dahinter zählt nicht");
    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_VERWORFEN, qs_eingabe_drücken(&e, "abc\x03"), "Strg+C");
    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_ENDE, qs_eingabe_drücken(&e, "a" T_RÜCK "\x04"), "Strg+D ohne Text");

    // Was nach dem Abschicken schon getippt war, gehört zur nächsten Eingabe
    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_ABGESCHICKT, qs_eingabe_drücken(&e, "eins\rzwei"), "Vorausgetippt");
    dst_eingabe_beginnen(&e);
    qs_eingabe_drücken(&e, "");
    TEST_ANNAHME_GL_TEXT("zwei|", qs_eingabe_zeigen(&e), "Vorausgetipptes bleibt");
    dst_eingabe_zerstören(&e);
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
eingabe_prüfer_folgen_und_einfügen_prüfen(BIS_betriebssystem_t* bs)
{
    (void)bs;
    DST_eingabe_t e;
    dst_eingabe_init(&e, qs_eingabe_vollständig, NULL);

    // Byte für Byte: Zeichen und Folgen kommen in beliebigen Stücken
    static const char tasten[] = "ä😈" T_LINKS "\x1b[200~x {\r\ny\t}\rz\x1b[31m\x1b[201~!";
    for (size_t i = 0; i < sizeof(tasten) - 1; ++i)
    {
        dst_eingabe_tasten(&e, tasten + i, 1);
        while (dst_eingabe_schritt(&e, false) != DST_EINGABE_NICHTS)
        {
        }
    }
    TEST_ANNAHME_GL_TEXT("äx {\ny\t}\nz[31m!|😈", qs_eingabe_zeigen(&e), "Stückweise und eingefügt");
    qs_eingabe_drücken(&e, "\x1a\x1a");
    TEST_ANNAHME_GL_TEXT("ä|😈", qs_eingabe_zeigen(&e), "Einfügen ist ein Schritt");

    // Ein einzelnes ESC steht erst fest, wenn nichts nachkommt
    dst_eingabe_beginnen(&e);
    qs_eingabe_drücken(&e, "a");
    dst_eingabe_tasten(&e, "\x1b", 1);
    TEST_ANNAHME_GL_G32(DST_EINGABE_NICHTS, dst_eingabe_schritt(&e, false), "ESC wartet");
    TEST_ANNAHME_GL_G32(DST_EINGABE_GEÄNDERT, dst_eingabe_schritt(&e, true), "ESC allein");
    qs_eingabe_drücken(&e, "[A");
    TEST_ANNAHME_GL_TEXT("a[A|", qs_eingabe_zeigen(&e), "Danach gewöhnliche Zeichen");

    // Ungültiges UTF-8 bleibt nicht hängen
    dst_eingabe_beginnen(&e);
    dst_eingabe_tasten(&e, "\xff\xc3", 2);
    dst_eingabe_schritt(&e, false);
    TEST_ANNAHME_GL_G32(DST_EINGABE_NICHTS, dst_eingabe_schritt(&e, false), "Halbes Zeichen wartet");
    TEST_ANNAHME_GL_G32(DST_EINGABE_GEÄNDERT, dst_eingabe_schritt(&e, true), "Halbes Zeichen am Ende");
    qs_eingabe_drücken(&e, T_LINKS T_LINKS T_RECHTS);
    TEST_ANNAHME_GL_G32(1, e.cursor, "Je ungültigem Byte ein Schritt");
    dst_eingabe_zerstören(&e);
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
eingabe_prüfer_verlauf_prüfen(BIS_betriebssystem_t* bs)
{
    DST_eingabe_t e;
    dst_eingabe_init(&e, qs_eingabe_vollständig, NULL);
    TEST_ANNAHME(dst_eingabe_verlauf_merken(&e, bis_text("eins")), "merken");
    TEST_ANNAHME(!dst_eingabe_verlauf_merken(&e, bis_text("eins")), "Wiederholung");
    TEST_ANNAHME(!dst_eingabe_verlauf_merken(&e, bis_text(" geheim")), "Führendes Leerzeichen");
    TEST_ANNAHME(!dst_eingabe_verlauf_merken(&e, bis_text("")), "Leer");
    dst_eingabe_verlauf_merken(&e, bis_text("F {\n    a\\n\n}"));
    dst_eingabe_verlauf_merken(&e, bis_text("drei"));
    static const QS_tasten_t folge[] = {
        { "neu" T_HOCH, "drei|" },
        { "neu" T_HOCH T_HOCH T_HOCH T_HOCH, "eins|" }, // ohne durch die Zeilen dazwischen zu laufen
        { "neu" T_HOCH T_HOCH T_RUNTER T_RUNTER, "neu|" },
        { T_HOCH T_HOCH T_RECHTS T_HOCH, "F {\n |   a\\n\n}" }, // nach einer anderen Taste wieder zeilenweise
        { "a\nb\x1b[5~", "drei|" },
        { "neu\x12" "ein", "eins|" },
        { "neu\x12" "i\x12", "eins|" },
        { "neu\x12" "ein" T_RÜCK T_RÜCK T_RÜCK "rei\x1b[D", "dre|i" },
        { "neu\x12" "ein\x07", "neu|" },
        { "neu\x12" "gibt es nicht\x07", "neu|" },
        { T_HOCH "X\x1a\x1a", "|" },
    };
    QS_TASTEN_PRÜFEN(e, folge);
    dst_eingabe_beginnen(&e);
    TEST_ANNAHME_GL_G32(DST_EINGABE_ABGESCHICKT, qs_eingabe_drücken(&e, "\x12" "ein\r"), "Gefundenes abschicken");

    // Datei: Umbrüche und '\\' überstehen den Weg, und von zu vielen Einträgen bleiben die letzten
    const char* pfad = "e/qs_eingabe_verlauf";
    bis_bs_datei_löschen(bs, bis_text((char*)pfad));
    for (g32 i = 0; i < 2 * DST_EINGABE_VERLAUF_MAX + 10; ++i)
    {
        char zeile[32];
        snprintf(zeile, sizeof(zeile), "Eintrag %d", i);
        TEST_ANNAHME(dst_eingabe_verlauf_anhängen(&e, pfad, bis_text(zeile)), "anhängen");
    }
    TEST_ANNAHME(dst_eingabe_verlauf_anhängen(&e, pfad, bis_sf_wert(&e.verlauf, 1)), "anhängen");
    dst_eingabe_zerstören(&e);
    for (g32 mal = 0; mal < 2; ++mal) // beim zweiten Mal aus der gekürzten Datei
    {
        dst_eingabe_init(&e, qs_eingabe_vollständig, NULL);
        dst_eingabe_verlauf_laden(&e, bs, pfad);
        TEST_ANNAHME_GL_G32(DST_EINGABE_VERLAUF_MAX, bis_sf_anzahl(&e.verlauf), "Nur die letzten Einträge");
        TEST_ANNAHME_GL_TEXT("F {\n    a\\n\n}", bis_sf_letztes(&e.verlauf)->daten, "Umbruch und Rückstrich");
        TEST_ANNAHME_GL_TEXT("Eintrag 1011", bis_sf_wert(&e.verlauf, 0).daten, "Der älteste, der bleibt");
        dst_eingabe_zerstören(&e);
    }
    BIS_datei_t datei = {0};
    TEST_ANNAHME(bs->DateiEinlesen(bis_text((char*)pfad), &datei), "lesen");
    TEST_ANNAHME(datei.größe < 20 * DST_EINGABE_VERLAUF_MAX, "Die Datei wächst nicht ohne Ende");
    bis_bs_datei_freigeben(bs, &datei);
    bis_bs_datei_löschen(bs, bis_text((char*)pfad));
    return prüfung_ergebnis_erfolg();
}

// Ein Terminal, das gerade genug versteht. Ein Zeichen je Zelle, breite belegen eine zweite
#define QS_SCHIRM_SPALTEN 20
#define QS_SCHIRM_ZEILEN 5
typedef struct QS_schirm_t
{
    char zellen[QS_SCHIRM_ZEILEN][QS_SCHIRM_SPALTEN][8];
    g32 zeile, spalte;
} QS_schirm_t;

static void
qs_schirm_schreiben(QS_schirm_t* s, const DST_puffer_t* p)
{
    for (g64 i = 0; i < p->größe;)
    {
        if (p->daten[i] == '\x1b')
        {
            g32 zahl = 0;
            for (i += 2; (unsigned char)p->daten[i] < 0x40; ++i)
            {
                zahl = p->daten[i] >= '0' && p->daten[i] <= '9' ? zahl * 10 + (p->daten[i] - '0') : zahl;
            }
            char art = p->daten[i++];
            if (art == 'A') s->zeile = s->zeile > zahl ? s->zeile - zahl : 0;
            if (art == 'C') s->spalte += zahl;
            for (g32 z = s->zeile; art == 'J' && z < QS_SCHIRM_ZEILEN; ++z)
            {
                g32 ab = z == s->zeile ? s->spalte : 0;
                memset(s->zellen[z][ab], 0, (size_t)(QS_SCHIRM_SPALTEN - ab) * 8);
            }
            continue;
        }
        if (p->daten[i] == '\r')
        {
            s->spalte = 0;
            i += 1;
            continue;
        }
        if (p->daten[i] == '\n')
        {
            s->zeile += 1;
            if (s->zeile == QS_SCHIRM_ZEILEN)
            {
                memmove(s->zellen[0], s->zellen[1], sizeof(s->zellen) - sizeof(s->zellen[0]));
                memset(s->zellen[QS_SCHIRM_ZEILEN - 1], 0, sizeof(s->zellen[0]));
                s->zeile -= 1;
            }
            i += 1;
            continue;
        }
        g32 breite = 0;
        g64 danach = eingabe_weiter(p->daten, p->größe, i, &breite);
        if (s->spalte < QS_SCHIRM_SPALTEN)
        {
            snprintf(s->zellen[s->zeile][s->spalte], 8, "%.*s", (int)(danach - i), p->daten + i);
        }
        s->spalte += breite;
        i = danach;
    }
}

// Der Schirm als Text, '_' unter dem Cursor
static const char*
qs_schirm_zeigen(const QS_schirm_t* s)
{
    qs_eingabe_stand[0] = '\0';
    for (g32 z = 0; z < QS_SCHIRM_ZEILEN; ++z)
    {
        g32 ende = QS_SCHIRM_SPALTEN;
        while (ende > 0 && s->zellen[z][ende - 1][0] == '\0')
        {
            ende -= 1;
        }
        for (g32 i = 0; i < ende || (z == s->zeile && i <= s->spalte); ++i)
        {
            strcat(qs_eingabe_stand, z == s->zeile && i == s->spalte ? "_" : i < QS_SCHIRM_SPALTEN ? s->zellen[z][i] : "");
        }
        strcat(qs_eingabe_stand, "\n");
    }
    size_t n = strlen(qs_eingabe_stand);
    while (n > 0 && qs_eingabe_stand[n - 1] == '\n')
    {
        qs_eingabe_stand[--n] = '\0';
    }
    return qs_eingabe_stand;
}

static Prüfung_Ergebnis
eingabe_prüfer_zeichnen_prüfen(BIS_betriebssystem_t* bs)
{
    (void)bs;
    DST_eingabe_t e;
    dst_eingabe_init(&e, qs_eingabe_vollständig, NULL);
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    static QS_schirm_t s;
    memset(&s, 0, sizeof(s));

    static const struct { const char* tasten; const char* schirm; w32 abschluss; } folge[] = {
        { "ab\nc", ">> ab\n.. c_", false },
        { T_LINKS, ">> ab\n.. _", false },
        { T_HOCH, ">> _b\n.. c", false },
        { "\x1b[1;5F 日本x", ">> ab\n.. c 日本x_", false },
        // Umbruch, die letzte Spalte bleibt frei
        { "\x15" "0123456789abcdefgh", ">> ab\n.. 0123456789abcdef\ngh_", false },
        { "\x01", ">> ab\n.. _123456789abcdef\ngh", false },
        // Höher als das Fenster: der Cursor bleibt zu sehen
        { "\x1b[1;5F\nd\ne\nf", ".. 0123456789abcdef\ngh\n.. d\n.. e\n.. f_", false },
        { "\x1b[1;5H", ">> _b\n.. 0123456789abcdef\ngh\n.. d\n.. e", false },
        { T_RUNTER, ">> ab\n.. _123456789abcdef\ngh\n.. d\n.. e", false },
        { "", "gh\n.. d\n.. e\n.. f\n_", true },
    };
    for (size_t i = 0; i < sizeof(folge) / sizeof(folge[0]); ++i)
    {
        qs_eingabe_drücken(&e, folge[i].tasten);
        DST_puffer_t ziel = {0};
        dst_eingabe_zeichnen(&e, NULL, 0, QS_SCHIRM_SPALTEN, QS_SCHIRM_ZEILEN, folge[i].abschluss, &sp, &ziel);
        qs_schirm_schreiben(&s, &ziel);
        TEST_ANNAHME_GL_TEXT(folge[i].schirm, qs_schirm_zeigen(&s), "Bildschirm");
    }

    // Tabulatoren zählen nach einem Umbruch ab dem Zeilenanfang, der Cursor steht trotzdem richtig
    dst_eingabe_beginnen(&e);
    memset(&s, 0, sizeof(s));
    qs_eingabe_drücken(&e, "\x1b[200~0123456789abcdefgh\tx\x1b[201~");
    DST_puffer_t mit_tab = {0};
    dst_eingabe_zeichnen(&e, NULL, 0, QS_SCHIRM_SPALTEN, QS_SCHIRM_ZEILEN, false, &sp, &mit_tab);
    qs_schirm_schreiben(&s, &mit_tab);
    TEST_ANNAHME_GL_TEXT(">> 0123456789abcdef\ngh  x_", qs_schirm_zeigen(&s), "Tabulator nach Umbruch");

    // Farben dürfen mitten in einer Zeile wechseln und über Umbrüche reichen
    dst_eingabe_beginnen(&e);
    qs_eingabe_drücken(&e, "ab c\nd");
    DST_eingabe_farbe_t farben[] = { { 0, 2, "36" }, { 3, 6, "32" } };
    DST_puffer_t ziel = {0};
    dst_eingabe_zeichnen(&e, farben, 2, QS_SCHIRM_SPALTEN, QS_SCHIRM_ZEILEN, true, &sp, &ziel);
    TEST_ANNAHME(strstr(ziel.daten,
        ">> \x1b[0;36mab\x1b[0m \x1b[0;32mc\x1b[0m\r\n.. \x1b[0;32md\x1b[0m\r\n") != NULL, "Farben");
    bis_speicher_arena_zerstören(&sp);
    dst_eingabe_zerstören(&e);
    return prüfung_ergebnis_erfolg();
}

// --- Farben der REPL ---

static char qs_farben_text[4096];

// Der Text mit »stil:…« um jedes gefärbte Stück, in spitzen Klammern
static const char*
qs_repl_farben(SPF_repl_t* repl, const char* eingabe, w32 mit_semantik, g64 cursor)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    repl_namen_t namen;
    bis_sf_init(&namen);
    if (mit_semantik)
    {
        repl_namen_bestimmen(repl, bis_text((char*)eingabe), &sp, &namen);
    }
    repl_farben_t farben;
    repl_farben_bestimmen(repl, &sp, bis_text((char*)eingabe), cursor, &namen, &farben);
    size_t n = 0;
    g32 bis = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&farben); ++i)
    {
        DST_eingabe_farbe_t f = bis_sf_wert(&farben, i);
        n += (size_t)snprintf(qs_farben_text + n, sizeof(qs_farben_text) - n, "%.*s<%s:%.*s>",
            (int)(f.von - bis), eingabe + bis, f.stil, (int)(f.bis - f.von), eingabe + f.von);
        bis = f.bis;
    }
    snprintf(qs_farben_text + n, sizeof(qs_farben_text) - n, "%s", eingabe + bis);
    bis_speicher_arena_zerstören(&sp);
    return qs_farben_text;
}

static Prüfung_Ergebnis
eingabe_prüfer_repl_farben_prüfen(BIS_betriebssystem_t* bs)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &flüchtig, *bs, repl);

    static const struct { const char* eingabe; const char* farben; } lexer[] = {
        { "x | G32 = 10. ## »Rest«", "x | <36:G32> = <33:10>. <90:## »Rest«>" },
        { "##( a\nb ##) wenn wahr", "<90:##( a\nb ##)> <35:wenn> <35:wahr>" },
        { "#ausgabe »a b«", "<35:#><35:ausgabe> <32:»a b«>" },
        { "#! 2,5", "<35:#><35:!> <33:2,5>" },
        { "p/wert", "p/wert" }, // hinter '/' ist jedes Wort ein Name
        { "Zeige(»offen", "Zeige(<32:»offen>" },
        { ":leeren", "<35::leeren>" },
        { ":unsinn", ":unsinn" },
    };
    for (size_t i = 0; i < sizeof(lexer) / sizeof(lexer[0]); ++i)
    {
        TEST_ANNAHME_GL_TEXT(lexer[i].farben, qs_repl_farben(repl, lexer[i].eingabe, false, -1), "Farben des Lexers");
    }
    TEST_ANNAHME_GL_TEXT("f<1;4:(>(a)<1;4:)>", qs_repl_farben(repl, "f((a))", false, 6), "Klammern am Cursor");
    TEST_ANNAHME_GL_TEXT("f(<1;4:(>a<1;4:)>)", qs_repl_farben(repl, "f((a))", false, 4), "Die Klammer unter dem Cursor");
    TEST_ANNAHME_GL_TEXT("f((a)", qs_repl_farben(repl, "f((a)", false, 1), "Ohne Gegenstück");

    static const QS_repl_schritt_t vorher[] = {
        { "x | G32 = 10", "" },
        { "Punkt || schablone { a | G32. }", "" },
        { "Mal || (n | G32) -> G32 { ergo n * x. }", "" },
        { "Farbe || variante { Rot. Blau. }", "" },
        { "MAX || 7", "" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, vorher, sizeof(vorher) / sizeof(vorher[0])) == NULL, "Vorbereitung");
    n64 verlauf = bis_sf_anzahl(&repl->verlauf);

    static const struct { const char* eingabe; const char* farben; } semantik[] = {
        { "Mal(x) + MAX", "<94:Mal>(x) + <33:MAX>" },
        { "Mal(", "<94:Mal>(" }, // noch offen
        { "p | Punkt = { /a = Mal(1", "p | <36:Punkt> = { /a = <94:Mal>(<33:1>" },
        { "F || (k | G32) -> Punkt {\n    ergo { /a = k", "<94:F> || (<3:k> | <36:G32>) -> <36:Punkt> {\n    <35:ergo> { /a = <3:k>" },
        { "#ausgabe Mal(x)", "<35:#><35:ausgabe> <94:Mal>(x)" },
        { "q | G32 = Mal(2).\nMal(q)", "q | <36:G32> = <94:Mal>(<33:2>).\n<94:Mal>(q)" },
        { "Unbekannt(x)", "Unbekannt(x)" },
        { "x = 99", "x = <33:99>" },
    };
    for (size_t i = 0; i < sizeof(semantik) / sizeof(semantik[0]); ++i)
    {
        TEST_ANNAHME_GL_TEXT(semantik[i].farben, qs_repl_farben(repl, semantik[i].eingabe, true, -1), "Farben der Semantik");
    }

    // Färben führt nichts aus und merkt sich nichts
    TEST_ANNAHME_GL_G32(verlauf, bis_sf_anzahl(&repl->verlauf), "Der Verlauf bleibt");
    static const QS_repl_schritt_t danach[] = { { "x", "10\n" }, { "q", NULL }, { "q | G32 = 3", "" }, { "Mal(q)", "30\n" } };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, danach, 4) == NULL, "Nach dem Färben");

    // Ein geänderter Text behält die Farben, die noch passen
    repl_namen_t alt;
    repl_namen_t neu;
    repl_namen_bestimmen(repl, bis_text("Mal(x) + Mal(q)"), &sp, &alt);
    repl_namen_verschieben(&sp, &alt, bis_text("Mal(x) + Mal(q)"), bis_text("Mal(xyz) + Mal(q)"), &neu);
    repl_farben_t farben;
    repl_farben_bestimmen(repl, &sp, bis_text("Mal(xyz) + Mal(q)"), -1, &neu, &farben);
    TEST_ANNAHME_GL_G32(2, bis_sf_anzahl(&farben), "Beide Aufrufe bleiben gefärbt");
    TEST_ANNAHME_GL_G32(11, bis_sf_wert(&farben, 1).von, "Der hintere ist mitgewandert");

    spf_repl_freigeben(repl);
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

static Prüfung_Ergebnis
eingabe_prüfer_repl_block_prüfen(BIS_betriebssystem_t* bs)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &flüchtig, *bs, repl);
    static const struct { char* block; const char* ausgabe; } blöcke[] = { // NULL: Fehler
        { "y | G32 = 5.\nF || (a | G32) -> G32 {\n    ergo a + y.\n}\n\nF(1)", "6\n" },
        { "F(\n    2\n)", "7\n" },
        { "wenn y == 4 { #ausgabe »a«. }\nsonst { #ausgabe »b«. }", "»b«\n" },
        { "  F(3) ## Ende", "8\n" },
        { "G || () -> G32\n", "" }, // Kopf ohne Rumpf
        { "z | G32 = »falsch«.\nF(1)", NULL },
        { ":ir", "IR-Ausgabe aktiviert.\n" },
    };
    for (size_t i = 0; i < sizeof(blöcke) / sizeof(blöcke[0]); ++i)
    {
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_repl_ergebnis_t erg = spf_repl_block_ausführen(repl, bis_text(blöcke[i].block), NULL, &puffer);
        DST_puffer_t text = {0}; // der Ausgabepuffer liegt nicht am Stück
        dst_puffer_anhängen(&sp, &text, "", 0);
        for (n64 k = 0; k < bis_sf_anzahl(&puffer); ++k)
        {
            dst_puffer_anhängen(&sp, &text, bis_sf_element(&puffer, k), 1);
        }
        if (blöcke[i].ausgabe == NULL || i == 4)
        {
            TEST_ANNAHME(i == 4 || !erg.erfolgreich, blöcke[i].block);
            TEST_ANNAHME(!erg.unvollständig, "Nichts bleibt offen");
            continue;
        }
        TEST_ANNAHME(erg.erfolgreich, blöcke[i].block);
        TEST_ANNAHME_GL_TEXT(blöcke[i].ausgabe, text.daten, blöcke[i].block);
    }
    spf_repl_freigeben(repl);

    // Beim Tippen analysierte Module dürfen `umgebung`-Feldern nicht die Plätze nehmen
    spf_repl_init(&sp, &flüchtig, *bs, repl);
    BIS_text_t modul = bis_text("e/qs_eingabe_modul.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(bs, modul, bis_text("#umgebung aus_modul | G64 = 3.\n")), "Datei schreiben");
    TEST_ANNAHME_GL_TEXT("<35:#><35:import> <32:»e/qs_eingabe_modul.sss«>",
        qs_repl_farben(repl, "#import »e/qs_eingabe_modul.sss«", true, -1), "Import färben");
    static const QS_repl_schritt_t schritte[] = {
        { "#umgebung eigenes | G64 = 9", "" },
        { "#import »e/qs_eingabe_modul.sss«", "" },
        { "umgebung/eigenes", "9\n" },
        { "umgebung/aus_modul", "3\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, schritte, sizeof(schritte) / sizeof(schritte[0])) == NULL, "Plätze der umgebung");
    bis_bs_datei_löschen(bs, modul);
    spf_repl_freigeben(repl);
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Eingabe_Prüfer
eingabe_prüfer(void)
{
    return (Eingabe_Prüfer){0};
}

static void
eingabe_prüfer_ausführen(BIS_betriebssystem_t* bs, Eingabe_Prüfer* prüfer, BIS_text_t name, Eingabe_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(bs));
}

void
eingabe_prüfer_alle_prüfungen_ausführen(BIS_betriebssystem_t* bs, Eingabe_Prüfer* prüfer, FILE* ausgabe)
{
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("Zeileneditor: Bearbeiten, Zeichen aus mehreren Teilen & Rückgängig"), eingabe_prüfer_bearbeiten_prüfen, ausgabe);
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("Zeileneditor: Mehrere Zeilen, Einrückung & Abschicken"), eingabe_prüfer_mehrere_zeilen_prüfen, ausgabe);
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("Zeileneditor: Zerstückelte Tastenfolgen & Einfügen"), eingabe_prüfer_folgen_und_einfügen_prüfen, ausgabe);
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("Zeileneditor: Verlauf, Suche & Datei"), eingabe_prüfer_verlauf_prüfen, ausgabe);
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("Zeileneditor: Zeichnen, Umbruch & kleines Fenster"), eingabe_prüfer_zeichnen_prüfen, ausgabe);
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("REPL-Farben: Lexer, Semantik & nichts wird ausgeführt"), eingabe_prüfer_repl_farben_prüfen, ausgabe);
    eingabe_prüfer_ausführen(bs, prüfer, bis_text("REPL: Block mit Ausdruck am Ende & Module aus dem Färben"), eingabe_prüfer_repl_block_prüfen, ausgabe);
}
