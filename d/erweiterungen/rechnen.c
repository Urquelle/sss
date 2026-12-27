// Beispiel einer Erweiterung in C: ein eigener Operator und eine eigene Anweisung (k/extensions.md)
//
//     x hoch 3                bindet stärker als `*`; wird zu `Potenz(x; 3)`
//     wiederhole 3 { … }      wird zu einer Schleife
//
// Bauen, von der Wurzel des Projekts aus:
//   Windows: clang -shared -fexec-charset=utf-8 -Iq/erw -o <Ordner>/rechnen.dll d/erweiterungen/rechnen.c
//   Linux:   clang -shared -fPIC -Iq/erw -o <Ordner>/rechnen.so d/erweiterungen/rechnen.c
#include "sss_erweiterung.h"

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })

enum { HOCH = 1, WIEDERHOLE };

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Auslöser(lauf, HOCH, TEXT("hoch"));
    e->Operator(lauf, HOCH, 85);
    e->Auslöser(lauf, WIEDERHOLE, TEXT("wiederhole"));
}

// Der Auslöser ist schon das ganze Glied
SSS_ERWEITERUNG_EXPORT int64_t
erweiterung_lexen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text)
{
    (void)text;
    int64_t größe = nummer == HOCH ? TEXT("hoch").größe : TEXT("wiederhole").größe;
    e->Glied(lauf, 0, größe, nummer, nummer == HOCH ? SSS_FARBE_OPERATOR : SSS_FARBE_SCHLÜSSELWORT);
    return größe;
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_lesen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links)
{
    SSS_glied_t g;
    e->Vorschau(lauf, 0, &g);
    if (!(g.nummer == HOCH && ort == SSS_ORT_OPERATOR) && !(g.nummer == WIEDERHOLE && ort == SSS_ORT_ANWEISUNG))
    {
        return NULL;
    }
    e->Weiter(lauf);
    // Bei einem Operator reicht der rechte Ausdruck nur so weit, wie seine Stärke es erlaubt
    SSS_knoten_t* erstes = links != NULL ? links : e->Lesen(lauf, SSS_ORT_AUSDRUCK);
    SSS_knoten_t* zweites = erstes == NULL ? NULL : e->Lesen(lauf, links != NULL ? SSS_ORT_AUSDRUCK : SSS_ORT_ANWEISUNG);
    if (zweites == NULL)
    {
        return NULL; // gemeldet hat es der Ersteller
    }
    SSS_knoten_t* erg = e->Eigener(lauf, ort, g.nummer, g.text);
    e->Anhängen(lauf, erg, erstes);
    e->Anhängen(lauf, erg, zweites);
    if (g.nummer == HOCH)
    {
        e->Benutzt(lauf, TEXT("Potenz"));
    }
    return erg;
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_ersetzen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* eigener)
{
    if (e->Nummer(lauf, eigener) == HOCH)
    {
        return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("Potenz($1; $2)"), eigener);
    }
    return e->Vorlage(lauf, SSS_ORT_ANWEISUNG, TEXT("für runde | 0..$1 { $2 }"), eigener);
}
