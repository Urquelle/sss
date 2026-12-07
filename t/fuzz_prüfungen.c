#include "fuzz_prüfungen.h"
#include "fuzz/fuzz_kern.h"

#include <string.h>

static n64
qs_fuzz_zufall(n64* zustand)
{
    n64 x = *zustand;
    x ^= x << 13;
    x ^= x >> 7;
    x ^= x << 17;
    *zustand = x;
    return x;
}

Fuzz_Prüfer
fuzz_prüfer(void)
{
    Fuzz_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

void
fuzz_prüfer_prüfung_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    Fuzz_Prüfer* prüfer,
    BIS_text_t name,
    Fuzz_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(speicher, bs, prüfer));
}

void
fuzz_prüfer_alle_prüfungen_ausführen(
    BIS_speicher_t* speicher,
    BIS_betriebssystem_t* bs,
    Fuzz_Prüfer* prüfer,
    FILE* ausgabe)
{
    fuzz_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("Fuzz Regression-Corpus Replay (t/fuzz/corpus)"), fuzz_prüfer_corpus_replay_prüfen, ausgabe);
    fuzz_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("Fuzz Pathologische & Defekte Eingaben"), fuzz_prüfer_pathologische_eingaben_prüfen, ausgabe);
    fuzz_prüfer_prüfung_ausführen(speicher, bs, prüfer, bis_text("Fuzz Deterministische Mutationen (500 Laeufe)"), fuzz_prüfer_deterministische_mutationen_prüfen, ausgabe);
}

Prüfung_Ergebnis
fuzz_prüfer_corpus_replay_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer)
{
    (void)speicher;
    (void)prüfer;

    const char* corpus_dateien[] = {
        "t/fuzz/corpus/01_grundlagen.sss",
        "t/fuzz/corpus/02_variante_weiche.sss",
        "t/fuzz/corpus/03_vertrag_generiks.sss",
        "t/fuzz/corpus/04_sicherheit_umgebung.sss",
        "t/fuzz/corpus/05_defekt_syntax.sss",
        "t/fuzz/corpus/06_unicode_utf8_kaputt.sss",
        "t/fuzz/corpus/07_tiefe_und_variante_regression.sss",
    };

    size_t anzahl = sizeof(corpus_dateien) / sizeof(corpus_dateien[0]);
    for (size_t i = 0; i < anzahl; ++i)
    {
        BIS_datei_t datei = {0};
        TEST_ANNAHME(
            bs->DateiEinlesen(bis_text((char*)corpus_dateien[i]), &datei),
            "Corpus-Seed-Datei konnte nicht eingelesen werden");

        sss_fuzz_eingabe_prüfen((const n8*)datei.inhalt.daten, (size_t)datei.inhalt.größe);
        bis_bs_datei_freigeben(bs, &datei);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fuzz_prüfer_pathologische_eingaben_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer)
{
    (void)speicher;
    (void)bs;
    (void)prüfer;

    const char* fälle[] = {
        "",
        " ",
        "\n\r\t",
        "##(",
        "##( ungeschlossener kommentar",
        "»ungeschlossener text",
        "\"ungeschlossener text",
        "\"\\x\\u\\n\\",
        "((((((((((((((((((",
        "))))))))))))))))))",
        "{{{{{{{{{{{{{{{{{{",
        "[[[[[[[[[[[[[[[[[[",
        "||||||||||",
        "A || B || C ||",
        "F || (a | ; b | ) -> (",
        "V || variante(N8) { A = . B | ( ; ). }",
        "Form || variante",
        "S || schablone { x | S. }",
        "M || #import \"../../../etc/passwd\".",
        "#lade \"nicht_vorhanden.sss\"",
        "#! solange wahr { }",
        "#umgebung x | =",
        "Ausführen || () -> G32 { weiche x { /A => 1. /B(a; b) wenn => { wert } sonst => } }",
        "impl Vertrag für { F || (*konst ego) -> [T] { ergo (1 +% 2) oder_ergo. } }",
        "schiebe_umgebung/unbekannt = 1 { schiebe_umgebung { annahme(1). unerreichbar. } }",
        "😈👨‍⚕️🙉 | [*]konst *dyn [4]G32 = undefiniert.",
        "0x 0b 999999999999999999999999999999 1,2,3 1..=..2",
    };

    size_t anzahl = sizeof(fälle) / sizeof(fälle[0]);
    for (size_t i = 0; i < anzahl; ++i)
    {
        sss_fuzz_eingabe_prüfen((const n8*)fälle[i], strlen(fälle[i]));
    }

    // Eingebettete NUL-Bytes und ungueltige UTF-8-Sequenzen
    const n8 binaer[] = {
        'A', ' ', '|', '|', 0x00, 0xFF, 0xFE, 0xC0, 0xAF, 0xE0, 0x80, 0xF5,
        '(', '{', '}', ')', '.', 0x00, 0x80, 0xBF
    };
    sss_fuzz_eingabe_prüfen(binaer, sizeof(binaer));

    // Tief verschachtelte Klammern (Stack-Sicherheit pruefen)
    char tief[256];
    for (g32 i = 0; i < 64; ++i)
    {
        tief[i] = '(';
        tief[64 + i] = ')';
    }
    tief[128] = '.';
    tief[129] = '\0';
    sss_fuzz_eingabe_prüfen((const n8*)tief, 129);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fuzz_prüfer_deterministische_mutationen_prüfen(BIS_speicher_t* speicher, BIS_betriebssystem_t* bs, Fuzz_Prüfer* prüfer)
{
    (void)speicher;
    (void)bs;
    (void)prüfer;

    const char* basis[] = {
        "Ausführen || () -> G32 { x | G32 = 1 + 2 * 3. wenn x > 0 { ergo x. } ergo 0. }",
        "Form || variante { Leer. Kreis | D32. } F || (f | Form) -> G32 { ergo weiche f { /Leer => 0. sonst => 1. }. }",
        "T || vertrag { Wert || (*konst ego) -> G32. } S || schablone { a | G32. } impl T für S { Wert || (*konst ego) -> G32 { ergo ego/a. } }",
        "Id || [T](x | T) -> T { ergo x. } Ausführen || () -> G32 { ergo Id(42). }",
        "#umgebung stufe | G32 = 1. Ausführen || () -> G32 { schiebe_umgebung/stufe = 2 { annahme(umgebung/stufe == 2). } ergo #! (3 + 4). }",
    };
    size_t basis_anzahl = sizeof(basis) / sizeof(basis[0]);

    n64 rng = 0x5EED1234CAFEBABEULL;
    n8 puffer[512];

    for (g32 runde = 0; runde < 500; ++runde)
    {
        const char* seed = basis[qs_fuzz_zufall(&rng) % basis_anzahl];
        size_t len = strlen(seed);
        if (len >= sizeof(puffer))
        {
            len = sizeof(puffer) - 1;
        }
        memcpy(puffer, seed, len);

        g32 anzahl_mutationen = (g32)(qs_fuzz_zufall(&rng) % 6) + 1;
        for (g32 m = 0; m < anzahl_mutationen; ++m)
        {
            n64 art = qs_fuzz_zufall(&rng) % 5;
            if (art == 0 && len > 0)
            {
                // Byte-Flip
                size_t pos = (size_t)(qs_fuzz_zufall(&rng) % len);
                puffer[pos] ^= (n8)(1U << (qs_fuzz_zufall(&rng) % 8));
            }
            else if (art == 1 && len > 0)
            {
                // Zufallszeichen einsetzen (inkl. SSS-Satzzeichen & UTF-8-Bytes)
                static const n8 alphabet[] = {
                    '.', ';', ',', '/', '|', ':', '(', ')', '{', '}', '[', ']',
                    '#', '!', '@', '*', '&', '%', '=', '<', '>', '+', '-', '\n',
                    ' ', '"', 0x00, 0xC2, 0xBB, 0xE2, 0x88, 0xA7, 0xFF
                };
                size_t pos = (size_t)(qs_fuzz_zufall(&rng) % len);
                puffer[pos] = alphabet[qs_fuzz_zufall(&rng) % sizeof(alphabet)];
            }
            else if (art == 2 && len > 2)
            {
                // Abschneiden (simuliert tippenden Benutzer im LSP)
                len = (size_t)(qs_fuzz_zufall(&rng) % len);
            }
            else if (art == 3 && len > 4)
            {
                // Block-Duplikation
                size_t von = (size_t)(qs_fuzz_zufall(&rng) % (len - 2));
                size_t stück = (size_t)(qs_fuzz_zufall(&rng) % 8) + 1;
                if (von + stück > len)
                {
                    stück = len - von;
                }
                if (len + stück < sizeof(puffer))
                {
                    memcpy(puffer + len, puffer + von, stück);
                    len += stück;
                }
            }
            else if (art == 4 && len > 1)
            {
                // Zeichen loeschen
                size_t pos = (size_t)(qs_fuzz_zufall(&rng) % len);
                memmove(puffer + pos, puffer + pos + 1, len - pos - 1);
                len -= 1;
            }
        }

        sss_fuzz_eingabe_prüfen(puffer, len);
    }

    return prüfung_ergebnis_erfolg();
}
