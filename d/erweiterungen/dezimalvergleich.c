// Beispiel einer Erweiterung in C: warnt vor `==` und `!=` zwischen Dezimalzahlen (k/extensions.md)
//
// Bauen, von der Wurzel des Projekts aus:
//   Windows: clang -shared -fexec-charset=utf-8 -Iq/erw -o <Ordner>/dezimalvergleich.dll d/erweiterungen/dezimalvergleich.c
//   Linux:   clang -shared -fPIC -Iq/erw -o <Ordner>/dezimalvergleich.so d/erweiterungen/dezimalvergleich.c
//
// Benutzen: `#erweiterung "dezimalvergleich".` in den Kopf einer Datei und `sss --erweiterungen <Ordner> datei.sss`
#include "sss_erweiterung.h"

#include <string.h>

static int
ist_gleich(SSS_text_t text, const char* wort)
{
    return text.größe == (int64_t)strlen(wort) && memcmp(text.daten, wort, (size_t)text.größe) == 0;
}

static int
ist_dezimal(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    SSS_text_t typ = e->Typname(lauf, knoten);
    return ist_gleich(typ, "D32") || ist_gleich(typ, "D64");
}

// Der Operator steht zwischen den beiden Operanden
static int
vergleicht_genau(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* datei, SSS_knoten_t* binär)
{
    SSS_stelle_t links;
    SSS_stelle_t rechts;
    e->Stelle(lauf, e->Kind(lauf, binär, 0), &links);
    e->Stelle(lauf, e->Kind(lauf, binär, 1), &rechts);
    SSS_text_t inhalt = e->Quelltext(lauf, datei);
    for (int64_t i = links.ende; i + 1 < rechts.anfang && i + 1 < inhalt.größe; ++i)
    {
        if ((inhalt.daten[i] == '=' || inhalt.daten[i] == '!') && inhalt.daten[i + 1] == '=')
        {
            return 1;
        }
    }
    return 0;
}

static void
knoten_prüfen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* datei, SSS_knoten_t* knoten)
{
    if (e->Art(lauf, knoten) == SSS_KNOTEN_AUSDRUCK_BINÄR && ist_dezimal(e, lauf, e->Kind(lauf, knoten, 0)) &&
        vergleicht_genau(e, lauf, datei, knoten))
    {
        static const char text[] = "Dezimalzahlen sind selten genau gleich; vergleiche ihren Abstand mit einer Schranke.";
        e->Melden(lauf, SSS_SCHWERE_WARNUNG, knoten, (SSS_text_t){ text, (int64_t)sizeof(text) - 1 });
    }
    int64_t anzahl = e->Kinderzahl(lauf, knoten);
    for (int64_t i = 0; i < anzahl; ++i)
    {
        knoten_prüfen(e, lauf, datei, e->Kind(lauf, knoten, i));
    }
}

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_datei(const SSS_ersteller_t* ersteller, SSS_lauf_t* lauf, SSS_knoten_t* datei)
{
    knoten_prüfen(ersteller, lauf, datei, datei);
}
