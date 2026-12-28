// Beispiel eines Frontends in C: Entscheidungstabellen in eigenen Dateien (k/extensions.md 3)
//
//     -- Porto in Cent. Die erste Zeile, die passt, gilt; ein - passt immer
//     typ Zone = Inland, Ausland
//
//     regel Porto(zone | Zone; gramm | N32) -> N32
//         /Inland | <= 500 | 390
//         /Inland | -      | 690
//         -       | -      | 1990
//
// Steht das in `regeln.matrix`, bringt `#import "regeln.matrix".` den Typ `Zone` und die Routine `Porto` mit. Eine
// Zelle ist ein Ausdruck in SSS, davor darf ein Vergleich stehen. Der Ersteller prüft sie wie jeden anderen und nennt bei
// Fehlern ihre Stelle in der Tabelle.
//
// Die Datei wird schon im Lexer zu SSS: Was der Benutzer geschrieben hat, geht mit `Sss` weiter und behält seine Stelle,
// alles andere kommt mit `Stattdessen` dazu. `typ` und `regel` sind nur eigene Glieder, damit der Editor sie färbt.
//
// Bauen, von der Wurzel des Projekts aus:
//   Windows: clang -shared -fexec-charset=utf-8 -Iq/erw -o <Ordner>/matrix.dll d/erweiterungen/matrix.c
//   Linux:   clang -shared -fPIC -Iq/erw -o <Ordner>/matrix.so d/erweiterungen/matrix.c
#include "sss_erweiterung.h"

#include <stdio.h>
#include <string.h>

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })
#define MAX_SPALTEN 32

// Nummern: die ganze Datei und das Wort am Anfang einer Deklaration
enum { MATRIX = 1, MATRIX_WORT };

// Ein Stück der Datei, ohne Leerraum am Rand
typedef struct Bereich
{
    int64_t anfang, ende;
} Bereich;

typedef struct Leser
{
    const SSS_ersteller_t* e;
    SSS_lauf_t* lauf;
    const char* daten;
    int64_t größe;
} Leser;

static int
ist_eins_von(char z, const char* zeichen)
{
    return z != '\0' && strchr(zeichen, z) != NULL;
}

static Bereich
kürzen(const Leser* l, int64_t anfang, int64_t ende)
{
    while (anfang < ende && ist_eins_von(l->daten[anfang], " \t\r\n"))
    {
        anfang += 1;
    }
    while (ende > anfang && ist_eins_von(l->daten[ende - 1], " \t\r\n"))
    {
        ende -= 1;
    }
    return (Bereich){ anfang, ende };
}

static int
steht(const Leser* l, Bereich b, const char* text)
{
    int64_t größe = (int64_t)strlen(text);
    return b.ende - b.anfang >= größe && memcmp(l->daten + b.anfang, text, (size_t)größe) == 0;
}

static void
fehler(const Leser* l, Bereich b, SSS_text_t text)
{
    l->e->MeldenBereich(l->lauf, SSS_SCHWERE_FEHLER, b.anfang, b.ende, text);
}

// Text, der nicht in der Datei steht, vor der Stelle `vor`
static void
dazu(const Leser* l, int64_t vor, SSS_text_t text)
{
    l->e->Stattdessen(l->lauf, vor, vor, text);
}

// Was der Benutzer geschrieben hat
static void
weitergeben(const Leser* l, int64_t anfang, int64_t ende)
{
    int64_t bis = l->e->Sss(l->lauf, anfang, ende);
    if (bis < ende)
    {
        fehler(l, (Bereich){ bis, bis + 1 }, TEXT("Diese Klammer schließt nichts."));
    }
}

// Das Zeichen `z` ab `anfang`, aber nicht in Klammern oder einem Text; `ende`, wenn es fehlt
static int64_t
suchen(const Leser* l, int64_t anfang, int64_t ende, char z)
{
    int tiefe = 0;
    for (int64_t i = anfang; i < ende; ++i)
    {
        char hier = l->daten[i];
        if (hier == '"' || steht(l, (Bereich){ i, ende }, "»"))
        {
            const char* zu = hier == '"' ? "\"" : "«";
            for (i += (int64_t)strlen(zu); i < ende && !steht(l, (Bereich){ i, ende }, zu); ++i) {}
            i += (int64_t)strlen(zu) - 1;
        }
        else if (hier == z && tiefe == 0)
        {
            return i;
        }
        tiefe += ist_eins_von(hier, "([{") ? 1 : ist_eins_von(hier, ")]}") ? -1 : 0;
    }
    return ende;
}

// `typ Zone = Inland, Ausland` wird zu `Zone || variante { Inland. Ausland. }`
static void
typ_lesen(const Leser* l, Bereich zeile)
{
    int64_t gleich = suchen(l, zeile.anfang, zeile.ende, '=');
    if (gleich == zeile.ende)
    {
        fehler(l, zeile, TEXT("Ein Typ braucht hinter »=« seine Fälle, mit Komma getrennt."));
        return;
    }
    l->e->Glied(l->lauf, zeile.anfang, zeile.anfang + 3, MATRIX_WORT, SSS_FARBE_SCHLÜSSELWORT);
    weitergeben(l, zeile.anfang + 3, gleich);
    l->e->Stattdessen(l->lauf, gleich, gleich + 1, TEXT("|| variante {"));
    for (int64_t i = gleich + 1; i <= zeile.ende;)
    {
        int64_t komma = suchen(l, i, zeile.ende, ',');
        weitergeben(l, i, komma);
        dazu(l, komma, TEXT("."));
        i = komma + 1;
    }
    dazu(l, zeile.ende, TEXT("}"));
}

// Eine Zeile der Tabelle wird zu `wenn zone == /Inland ∧ gramm <= 500 { ergo 390. }`. Liefert, ob sie immer passt
static int
zeile_lesen(const Leser* l, Bereich zeile, const Bereich* namen, int spalten)
{
    Bereich zellen[MAX_SPALTEN + 1];
    int anzahl = 0;
    for (int64_t i = zeile.anfang; i <= zeile.ende;)
    {
        int64_t strich = suchen(l, i, zeile.ende, '|');
        if (anzahl <= spalten)
        {
            zellen[anzahl] = kürzen(l, i, strich);
        }
        anzahl += 1;
        i = strich + 1;
    }
    if (anzahl != spalten + 1)
    {
        char text[128];
        int größe = snprintf(text, sizeof(text), "Diese Zeile braucht mit dem Ergebnis %d Zellen, hat aber %d.",
            spalten + 1, anzahl);
        fehler(l, zeile, (SSS_text_t){ text, größe });
        return 0;
    }

    int bedingungen = 0;
    for (int i = 0; i < spalten; ++i)
    {
        static const char* const vergleiche[] = { "<", ">", "==", "!=" };
        Bereich zelle = zellen[i];
        if (zelle.ende - zelle.anfang == 1 && l->daten[zelle.anfang] == '-')
        {
            continue;
        }
        int vergleich = 0;
        for (size_t k = 0; k < sizeof(vergleiche) / sizeof(vergleiche[0]); ++k)
        {
            vergleich = vergleich || steht(l, zelle, vergleiche[k]);
        }
        dazu(l, zelle.anfang, bedingungen == 0 ? TEXT("wenn") : TEXT("∧"));
        dazu(l, zelle.anfang, (SSS_text_t){ l->daten + namen[i].anfang, namen[i].ende - namen[i].anfang });
        if (!vergleich)
        {
            dazu(l, zelle.anfang, TEXT("=="));
        }
        weitergeben(l, zelle.anfang, zelle.ende);
        bedingungen += 1;
    }
    Bereich ergebnis = zellen[spalten];
    dazu(l, ergebnis.anfang, bedingungen > 0 ? TEXT("{ ergo") : TEXT("ergo"));
    weitergeben(l, ergebnis.anfang, ergebnis.ende);
    dazu(l, ergebnis.ende, bedingungen > 0 ? TEXT(". }") : TEXT("."));
    return bedingungen == 0;
}

// Der Kopf einer Regel ist der einer Routine, nur ohne `||`. Liefert die Zahl der Parameter, -1 bei einem Fehler
static int
kopf_lesen(const Leser* l, Bereich zeile, Bereich* namen)
{
    int64_t auf = suchen(l, zeile.anfang, zeile.ende, '(');
    int64_t zu = auf < zeile.ende ? suchen(l, auf + 1, zeile.ende, ')') : zeile.ende;
    int anzahl = 0;
    for (int64_t i = auf + 1; i < zu && anzahl < MAX_SPALTEN;)
    {
        int64_t ende = suchen(l, i, zu, ';');
        namen[anzahl++] = kürzen(l, i, suchen(l, i, ende, '|'));
        i = ende + 1;
    }
    if (zu == zeile.ende || anzahl == 0)
    {
        fehler(l, zeile, TEXT("Eine Regel beginnt mit »regel Name(spalte | Typ; …) -> Typ«."));
        return -1;
    }
    l->e->Glied(l->lauf, zeile.anfang, zeile.anfang + 5, MATRIX_WORT, SSS_FARBE_SCHLÜSSELWORT);
    weitergeben(l, zeile.anfang + 5, auf);
    dazu(l, auf, TEXT("||"));
    weitergeben(l, auf, zeile.ende);
    dazu(l, zeile.ende, TEXT("{"));
    return anzahl;
}

static void
regel_schließen(const Leser* l, Bereich kopf, int64_t ende, int vollständig)
{
    if (!vollständig)
    {
        fehler(l, kopf, TEXT("Dieser Regel fehlt eine letzte Zeile, die immer passt: in jeder Spalte ein »-«."));
        dazu(l, ende, TEXT("unerreichbar.")); // sonst käme der Fehler noch einmal, für das erzeugte SSS
    }
    dazu(l, ende, TEXT("}"));
}

SSS_ERWEITERUNG_EXPORT int64_t
erweiterung_lexen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text)
{
    (void)nummer;
    Leser l = { e, lauf, text->daten, text->größe };
    Bereich namen[MAX_SPALTEN];
    Bereich kopf = {0};
    int spalten = 0; // der offenen Regel; 0: keine
    int vollständig = 0;
    int64_t zuletzt = 0; // Ende der letzten Zeile, die nicht leer war
    for (int64_t i = 0; i < l.größe;)
    {
        int64_t anfang = i;
        while (i < l.größe && l.daten[i] != '\n')
        {
            i += 1;
        }
        Bereich zeile = kürzen(&l, anfang, i);
        i += 1;
        if (zeile.anfang == zeile.ende || steht(&l, zeile, "--"))
        {
            continue;
        }
        if (zeile.anfang > anfang && spalten != 0) // eingerückt
        {
            if (vollständig)
            {
                e->MeldenBereich(lauf, SSS_SCHWERE_WARNUNG, zeile.anfang, zeile.ende,
                    TEXT("Diese Zeile gilt nie: Eine davor passt immer."));
            }
            else if (spalten > 0)
            {
                vollständig = zeile_lesen(&l, zeile, namen, spalten);
                zuletzt = zeile.ende;
            }
            continue;
        }
        if (spalten > 0)
        {
            regel_schließen(&l, kopf, zuletzt, vollständig);
        }
        spalten = 0;
        zuletzt = zeile.ende;
        if (steht(&l, zeile, "typ "))
        {
            typ_lesen(&l, zeile);
        }
        else if (steht(&l, zeile, "regel "))
        {
            kopf = zeile;
            vollständig = 0;
            spalten = kopf_lesen(&l, zeile, namen);
        }
        else
        {
            fehler(&l, zeile, TEXT("Hier beginnt »typ« oder »regel«; die Zeilen einer Regel sind eingerückt."));
        }
    }
    if (spalten > 0)
    {
        regel_schließen(&l, kopf, zuletzt, vollständig);
    }
    return l.größe;
}

// Hinter `typ` und `regel` stehen nur noch Glieder von SSS
SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_lesen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links)
{
    (void)links;
    e->Weiter(lauf);
    return e->Lesen(lauf, ort);
}

// Den Inhalt der Zellen und Typen liest der Ersteller, dort antwortet er auch dem Editor. Hier geht es um den Rest
SSS_ERWEITERUNG_EXPORT void
erweiterung_editor(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t dienst, int64_t stelle, SSS_knoten_t* datei)
{
    SSS_text_t text = e->Quelltext(lauf, datei);
    int64_t wort = stelle;
    while (wort > 0 && !ist_eins_von(text.daten[wort - 1], " \t\r\n|"))
    {
        wort -= 1;
    }
    int am_anfang = wort == 0 || text.daten[wort - 1] == '\n';
    if (dienst == SSS_DIENST_VERVOLLSTÄNDIGUNG && am_anfang)
    {
        e->Vorschlag(lauf, TEXT("typ"), TEXT("typ Name = A, B"), SSS_FARBE_SCHLÜSSELWORT);
        e->Vorschlag(lauf, TEXT("regel"), TEXT("regel Name(spalte | Typ) -> Typ"), SSS_FARBE_SCHLÜSSELWORT);
    }
    else if (dienst == SSS_DIENST_HOVER && am_anfang && text.daten[wort] == 't')
    {
        e->Zeige(lauf, TEXT("`typ Name = A, B` ist eine `variante` mit diesen Fällen."));
    }
    else if (dienst == SSS_DIENST_HOVER && am_anfang && text.daten[wort] == 'r')
    {
        e->Zeige(lauf, TEXT("`regel` ist eine Routine: Es gilt die erste Zeile, die passt."));
    }
    else if (dienst == SSS_DIENST_HOVER && !am_anfang && text.daten[wort] == '-')
    {
        e->Zeige(lauf, TEXT("`-` passt immer."));
    }
}

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Frontend(lauf, MATRIX);
}
