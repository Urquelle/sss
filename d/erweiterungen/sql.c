// Beispiel einer Erweiterung in C: Abfragen als eigener Block im Quelltext (k/extensions.md)
//
//     älteste |= #sql { select name from personen where alter > {grenze} }.
//
// Der Ersteller macht daraus einen Aufruf der Routine `Abfrage`, die in der Datei stehen muss:
//
//     älteste |= Abfrage("select name from personen where alter > ?"; /Zahl(G64(grenze))).
//
// So gelangt ein Wert nie in den Text der Abfrage, und einen Typ, den die Datenbank nicht kennt, meldet schon der
// Ersteller.
//
// Im Editor beschreibt eine Schablone der Datei eine Tabelle: `Personen || schablone { name | Text. alter | N32. }`. In der
// Abfrage gehen dann Vervollständigung, Hover und Sprungziel für Tabellen und Spalten; Groß- und Kleinschreibung zählt
// dabei nicht. Für die Übersetzung spielen solche Schablonen keine Rolle.
//
// Bauen, von der Wurzel des Projekts aus:
//   Windows: clang -shared -fexec-charset=utf-8 -Iq/erw -o <Ordner>/sql.dll d/erweiterungen/sql.c
//   Linux:   clang -shared -fPIC -Iq/erw -o <Ordner>/sql.so d/erweiterungen/sql.c
#include "sss_erweiterung.h"

#include <stdio.h>
#include <string.h>

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })
#define MAX_ABFRAGE 4096
#define MAX_WERTE   64

// Nummern der eigenen Glieder und Knoten
enum { SQL = 1, SQL_STÜCK, SQL_WERT_AUF, SQL_WERT_ZU };

typedef struct Puffer
{
    int64_t länge;
    char daten[MAX_ABFRAGE];
} Puffer;

static int
anhängen(Puffer* puffer, const char* daten, int64_t größe)
{
    if (puffer->länge + größe > MAX_ABFRAGE)
    {
        return 0;
    }
    memcpy(puffer->daten + puffer->länge, daten, (size_t)größe);
    puffer->länge += größe;
    return 1;
}

// --- Lexer ---

static int
ist_wort(char z)
{
    return (z >= 'a' && z <= 'z') || (z >= 'A' && z <= 'Z') || (z >= '0' && z <= '9') || z == '_' || (z & 0x80) != 0;
}

static const char* const wörter[] = {
    "select", "from", "where", "and", "or", "not", "order", "by", "insert", "into", "values", "update", "set",
    "delete", "as", "join", "on", "limit" };

static uint32_t
farbe(const char* wort, int64_t größe)
{
    if (wort[0] >= '0' && wort[0] <= '9')
    {
        return SSS_FARBE_ZAHL;
    }
    for (size_t i = 0; i < sizeof(wörter) / sizeof(wörter[0]); ++i)
    {
        if ((int64_t)strlen(wörter[i]) == größe && memcmp(wörter[i], wort, (size_t)größe) == 0)
        {
            return SSS_FARBE_SCHLÜSSELWORT;
        }
    }
    return SSS_FARBE_FELD;
}

SSS_ERWEITERUNG_EXPORT int64_t
erweiterung_lexen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text)
{
    (void)nummer;
    for (int64_t i = 0; i < text->größe;)
    {
        char z = text->daten[i];
        int64_t ende = i + 1;
        if (z == ' ' || z == '\t' || z == '\r' || z == '\n')
        {
            i = ende;
            continue;
        }
        if (z == '{')
        {
            // Dazwischen liest der Ersteller; er hört vor der Klammer auf, die zu dieser gehört
            e->Glied(lauf, i, i + 1, SQL_WERT_AUF, SSS_FARBE_OPERATOR);
            ende = e->Sss(lauf, i + 1, text->größe);
            if (ende >= text->größe || text->daten[ende] != '}')
            {
                e->Melden(lauf, SSS_SCHWERE_FEHLER, NULL, TEXT("In der Abfrage fehlt eine Klammer '}'."));
                return text->größe;
            }
            e->Glied(lauf, ende, ende + 1, SQL_WERT_ZU, SSS_FARBE_OPERATOR);
            i = ende + 1;
            continue;
        }
        uint32_t f = SSS_FARBE_KEINE;
        if (z == '\'')
        {
            while (ende < text->größe && text->daten[ende] != '\'')
            {
                ende += 1;
            }
            ende += ende < text->größe;
            f = SSS_FARBE_TEXT;
        }
        else if (ist_wort(z))
        {
            while (ende < text->größe && ist_wort(text->daten[ende]))
            {
                ende += 1;
            }
            f = farbe(text->daten + i, ende - i);
        }
        e->Glied(lauf, i, ende, SQL_STÜCK, f);
        i = ende;
    }
    return text->größe;
}

// --- Parser ---

// Aus dem Block wird ein Text: jeder Wert ein »?«, jede Lücke ein Leerzeichen
SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_lesen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links)
{
    (void)links;
    SSS_glied_t g;
    if (ort != SSS_ORT_AUSDRUCK || !e->Vorschau(lauf, 0, &g) || g.nummer != SQL)
    {
        return NULL;
    }
    e->Weiter(lauf);

    SSS_knoten_t* werte[MAX_WERTE];
    int64_t anzahl = 0;
    Puffer text = {0};
    int gut = 1;
    int64_t zuletzt = -1; // wo das vorige Stück aufhörte
    while (e->Vorschau(lauf, 0, &g) && g.nummer != SSS_GLIED_BLOCKENDE)
    {
        e->Weiter(lauf);
        gut = gut && (zuletzt < 0 || g.stelle.anfang == zuletzt || anhängen(&text, " ", 1));
        zuletzt = g.stelle.ende;
        if (g.nummer != SQL_WERT_AUF)
        {
            gut = gut && anhängen(&text, g.text.daten, g.text.größe);
            continue;
        }
        SSS_knoten_t* wert = e->Lesen(lauf, SSS_ORT_AUSDRUCK);
        if (wert == NULL)
        {
            return NULL; // gemeldet hat es der Ersteller
        }
        gut = gut && anzahl < MAX_WERTE && anhängen(&text, "?", 1);
        if (gut)
        {
            werte[anzahl++] = wert;
        }
        if (!e->Vorschau(lauf, 0, &g) || g.nummer != SQL_WERT_ZU)
        {
            e->Melden(lauf, SSS_SCHWERE_FEHLER, wert, TEXT("Zwischen { und } steht genau ein Ausdruck."));
            return NULL;
        }
        zuletzt = g.stelle.ende;
        e->Weiter(lauf);
    }
    e->Weiter(lauf);
    if (!gut)
    {
        e->Melden(lauf, SSS_SCHWERE_FEHLER, NULL, TEXT("Diese Abfrage ist zu lang."));
        return NULL;
    }

    SSS_knoten_t* erg = e->Eigener(lauf, SSS_ORT_AUSDRUCK, SQL, (SSS_text_t){ text.daten, text.länge });
    for (int64_t i = 0; i < anzahl; ++i)
    {
        e->Anhängen(lauf, erg, werte[i]);
    }
    // In einer Konstante oder einem `#wenn` wird die Routine sonst nicht gefunden
    e->Benutzt(lauf, TEXT("Abfrage"));
    return erg;
}

// --- Semantik ---

// Wie der Wert mit dieser Nummer übergeben wird, als Format; NULL: gar nicht
static const char*
übergabe(SSS_text_t typ)
{
    static const char* const zahlen[] = { "G8", "G16", "G32", "G64", "N8", "N16", "N32" };
    if (typ.größe == 4 && memcmp(typ.daten, "Text", 4) == 0)
    {
        return "; /Wort($%d)";
    }
    for (size_t i = 0; i < sizeof(zahlen) / sizeof(zahlen[0]); ++i)
    {
        if ((int64_t)strlen(zahlen[i]) == typ.größe && memcmp(zahlen[i], typ.daten, (size_t)typ.größe) == 0)
        {
            return "; /Zahl(G64($%d))";
        }
    }
    // Der Typ steht nicht fest: Den Fehler im Ausdruck meldet der Ersteller, sobald er im Ersatz steht
    return typ.größe == 0 ? "; $%d" : NULL;
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_ersetzen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* eigener)
{
    // Doppelt so groß wie der Text höchstens: vor `"` und `\` kommt ein `\`
    char vorlage[2 * MAX_ABFRAGE + 32 * MAX_WERTE + 16] = "Abfrage(\"";
    size_t länge = strlen(vorlage);
    SSS_text_t text = e->Name(lauf, eigener);
    for (int64_t i = 0; i < text.größe; ++i)
    {
        if (text.daten[i] == '"' || text.daten[i] == '\\')
        {
            vorlage[länge++] = '\\';
        }
        vorlage[länge++] = text.daten[i];
    }
    vorlage[länge++] = '"';
    int64_t werte = e->Kinderzahl(lauf, eigener);
    for (int64_t k = 0; k < werte; ++k)
    {
        SSS_knoten_t* wert = e->Kind(lauf, eigener, k);
        const char* form = übergabe(e->Typname(lauf, wert));
        if (form == NULL)
        {
            e->Melden(lauf, SSS_SCHWERE_FEHLER, wert, TEXT("Eine Abfrage nimmt nur Text und ganze Zahlen."));
            return NULL;
        }
        länge += (size_t)snprintf(vorlage + länge, 32, form, (int)k + 1);
    }
    vorlage[länge++] = ')';
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, (SSS_text_t){ vorlage, (int64_t)länge }, eigener);
}

// --- Editor ---

static int
gleich(SSS_text_t a, SSS_text_t b)
{
    int erg = a.größe == b.größe;
    for (int64_t i = 0; erg && i < a.größe; ++i)
    {
        char x = a.daten[i];
        char y = b.daten[i];
        erg = (x >= 'A' && x <= 'Z' ? x + 32 : x) == (y >= 'A' && y <= 'Z' ? y + 32 : y);
    }
    return erg;
}

// Hinter diesen Wörtern steht eine Tabelle
static int
vor_tabelle(SSS_text_t wort)
{
    return gleich(wort, TEXT("from")) || gleich(wort, TEXT("join")) || gleich(wort, TEXT("into")) ||
        gleich(wort, TEXT("update"));
}

typedef struct Blick
{
    const SSS_ersteller_t* e;
    SSS_lauf_t* lauf;
    SSS_knoten_t* datei;
} Blick;

// Die Schablone Nummer `index` der Datei; NULL, wenn dort etwas anderes deklariert ist
static SSS_knoten_t*
schablone(const Blick* b, int64_t index)
{
    SSS_knoten_t* dekl = b->e->Kind(b->lauf, b->e->Kind(b->lauf, b->datei, index), 0);
    return b->e->Art(b->lauf, dekl) == SSS_KNOTEN_DEKLARATION_SCHABLONE ? dekl : NULL;
}

static SSS_knoten_t*
tabelle(const Blick* b, SSS_text_t name)
{
    for (int64_t i = 0; i < b->e->Kinderzahl(b->lauf, b->datei); ++i)
    {
        SSS_knoten_t* t = schablone(b, i);
        if (t != NULL && gleich(b->e->Name(b->lauf, t), name))
        {
            return t;
        }
    }
    return NULL;
}

// Die Tabelle Nummer `index`, die der Block um die Stelle nennt. Andere Blöcke darin oder darum zählen nicht mit
static SSS_knoten_t*
tabelle_der_abfrage(const Blick* b, int64_t index)
{
    SSS_glied_t g;
    int64_t i = 0;
    for (int tiefe = 1; b->e->Vorschau(b->lauf, i - 1, &g);)
    {
        i -= 1;
        tiefe += g.nummer == SSS_GLIED_BLOCKENDE ? 1 : g.nummer == SQL ? -1 : 0;
        if (tiefe == 0)
        {
            break;
        }
    }
    SSS_text_t davor = TEXT("");
    for (int tiefe = 0; b->e->Vorschau(b->lauf, i, &g); ++i)
    {
        tiefe += g.nummer == SQL ? 1 : g.nummer == SSS_GLIED_BLOCKENDE ? -1 : 0;
        if (tiefe <= 0)
        {
            break;
        }
        if (tiefe == 1 && g.nummer == SQL_STÜCK)
        {
            SSS_knoten_t* t = vor_tabelle(davor) ? tabelle(b, g.text) : NULL;
            if (t != NULL && index-- == 0)
            {
                return t;
            }
            davor = g.text;
        }
    }
    return NULL;
}

// Der Name der Spalte in der Tabelle `t`; NULL, wenn sie keine solche hat
static SSS_knoten_t*
spalte(const Blick* b, SSS_knoten_t* t, SSS_text_t name)
{
    for (int64_t i = 1; i < b->e->Kinderzahl(b->lauf, t); ++i)
    {
        SSS_knoten_t* feld = b->e->Kind(b->lauf, t, i);
        for (int64_t k = 0; k < b->e->Kinderzahl(b->lauf, feld); ++k)
        {
            SSS_knoten_t* n = b->e->Kind(b->lauf, feld, k);
            if (b->e->Art(b->lauf, n) == SSS_KNOTEN_AUSDRUCK_BEZEICHNER && gleich(b->e->Name(b->lauf, n), name))
            {
                return n;
            }
        }
    }
    return NULL;
}

static void
vorschlagen(const Blick* b)
{
    SSS_glied_t davor;
    SSS_glied_t punkt;
    b->e->Vorschau(b->lauf, -1, &davor);
    if (vor_tabelle(davor.text))
    {
        for (int64_t i = 0; i < b->e->Kinderzahl(b->lauf, b->datei); ++i)
        {
            b->e->Vorschlag(b->lauf, b->e->Name(b->lauf, schablone(b, i)), TEXT("Tabelle"), SSS_FARBE_TYP);
        }
        return;
    }
    // Hinter `personen.` nur deren Spalten, sonst die aller Tabellen der Abfrage
    int qualifiziert = gleich(davor.text, TEXT(".")) && b->e->Vorschau(b->lauf, -2, &punkt);
    SSS_knoten_t* t;
    for (int64_t i = 0; (t = tabelle_der_abfrage(b, i)) != NULL; ++i)
    {
        for (int64_t k = 1; k < b->e->Kinderzahl(b->lauf, t); ++k)
        {
            SSS_knoten_t* feld = b->e->Kind(b->lauf, t, k);
            for (int64_t n = 0; n < b->e->Kinderzahl(b->lauf, feld); ++n)
            {
                SSS_knoten_t* name = b->e->Kind(b->lauf, feld, n);
                if (b->e->Art(b->lauf, name) == SSS_KNOTEN_AUSDRUCK_BEZEICHNER &&
                    b->e->Art(b->lauf, feld) == SSS_KNOTEN_DEKLARATION_VARIABLE &&
                    (!qualifiziert || gleich(b->e->Name(b->lauf, t), punkt.text)))
                {
                    b->e->Vorschlag(
                        b->lauf, b->e->Name(b->lauf, name), b->e->Typname(b->lauf, name), SSS_FARBE_FELD);
                }
            }
        }
    }
    for (size_t i = 0; !qualifiziert && i < sizeof(wörter) / sizeof(wörter[0]); ++i)
    {
        b->e->Vorschlag(
            b->lauf, (SSS_text_t){ wörter[i], (int64_t)strlen(wörter[i]) }, TEXT("SQL"), SSS_FARBE_SCHLÜSSELWORT);
    }
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_editor(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t dienst, int64_t stelle, SSS_knoten_t* datei)
{
    Blick b = { e, lauf, datei };
    if (dienst == SSS_DIENST_VERVOLLSTÄNDIGUNG)
    {
        vorschlagen(&b);
        return;
    }
    SSS_glied_t g;
    if (!e->Vorschau(lauf, 0, &g) || g.nummer != SQL_STÜCK || g.stelle.anfang > stelle)
    {
        return;
    }
    SSS_knoten_t* t = tabelle(&b, g.text);
    SSS_knoten_t* gefunden = e->Kind(lauf, t, 0); // ihr Name
    for (int64_t i = 0; gefunden == NULL && (t = tabelle_der_abfrage(&b, i)) != NULL; ++i)
    {
        gefunden = spalte(&b, t, g.text);
    }
    if (gefunden == NULL)
    {
        return;
    }
    if (dienst == SSS_DIENST_SPRUNGZIEL)
    {
        SSS_stelle_t s;
        e->Stelle(lauf, gefunden, &s);
        e->Sprungziel(lauf, s.datei, s.anfang, s.ende);
        return;
    }
    int ist_tabelle = gefunden == e->Kind(lauf, t, 0);
    SSS_text_t text = ist_tabelle ? e->Quelltext(lauf, t) : e->Name(lauf, gefunden);
    SSS_text_t typ = ist_tabelle ? TEXT("") : e->Typname(lauf, gefunden);
    SSS_text_t name = e->Name(lauf, t);
    char zeigen[2048];
    int größe = snprintf(zeigen, sizeof(zeigen), "```sss\n%.*s%s%.*s\n```\n\n%s `%.*s`", (int)text.größe, text.daten,
        ist_tabelle ? "" : " | ", (int)typ.größe, typ.daten, ist_tabelle ? "Tabelle" : "Spalte von", (int)name.größe,
        name.daten);
    if (größe > 0 && größe < (int)sizeof(zeigen))
    {
        e->Zeige(lauf, (SSS_text_t){ zeigen, größe });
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
    e->Rohblock(lauf, SQL, TEXT("#sql"));
}
