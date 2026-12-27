// Beispiel einer Erweiterung in C, die gewöhnliches SSS anders versteht (k/extensions.md)
//
// Vor der Prüfung:   Zeige(a * 2)      gibt auch den Quelltext aus: ZeigeWert(»a * 2«; …)
// Nach der Prüfung:  a : b             wird bei G64 zu Teile(a; b), das eine Null abfangen kann
// Statt eines Fehlers, wenn es sonst keinen Sinn ergibt:
//                    x/Quadrat()       ruft die Routine Quadrat(x)
//                    »Nr. « + 5        verbindet Texte: Verbunden(»Nr. «; 5)
//                    t | Text = 5      schreibt die Zahl als Text
//                    konf_name         liest Einstellung(»name«)
//
// Die Routinen dazu bringt das Programm mit, siehe d/beispiel_eingriffe.sss.
//
// Bauen, von der Wurzel des Projekts aus:
//   Windows: clang -shared -fexec-charset=utf-8 -Iq/erw -o <Ordner>/bequem.dll d/erweiterungen/bequem.c
//   Linux:   clang -shared -fPIC -Iq/erw -o <Ordner>/bequem.so d/erweiterungen/bequem.c
#include "sss_erweiterung.h"

#include <stdio.h>
#include <string.h>

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })
#define VORLAGE_MAX 512

static int
ist(SSS_text_t a, SSS_text_t b)
{
    return a.größe == b.größe && memcmp(a.daten, b.daten, (size_t)a.größe) == 0;
}

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Eingriff(lauf, SSS_VOR_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_AUFRUF);
    e->Eingriff(lauf, SSS_NACH_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_BINÄR);
    e->Eingriff(lauf, SSS_STATT_FEHLER, SSS_FEHLER_NAME);
    e->Eingriff(lauf, SSS_STATT_FEHLER, SSS_FEHLER_EIGENSCHAFT);
    e->Eingriff(lauf, SSS_STATT_FEHLER, SSS_FEHLER_OPERATOR);
    e->Eingriff(lauf, SSS_STATT_FEHLER, SSS_FEHLER_UMWANDLUNG);
    e->Benutzt(lauf, TEXT("Teile")); // damit `a : b` auch in einer Konstanten geht
}

// Zeige(ausdruck): Der Quelltext steht nur hier noch da
static SSS_knoten_t*
zeigen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* aufruf)
{
    SSS_text_t quelltext = e->Quelltext(lauf, e->Kind(lauf, aufruf, 1));
    if (!ist(e->Name(lauf, e->Kind(lauf, aufruf, 0)), TEXT("Zeige")) || e->Kinderzahl(lauf, aufruf) != 2 ||
        quelltext.größe > VORLAGE_MAX / 4)
    {
        return NULL;
    }
    // Der Quelltext wird selbst zu einem Text, auch wenn darin einer steht
    char inhalt[VORLAGE_MAX / 2 + 1];
    int länge = 0;
    for (int64_t i = 0; i < quelltext.größe; ++i)
    {
        if (quelltext.daten[i] == '"' || quelltext.daten[i] == '\\')
        {
            inhalt[länge++] = '\\';
        }
        inhalt[länge++] = quelltext.daten[i];
    }
    char vorlage[VORLAGE_MAX];
    int n = snprintf(vorlage, sizeof(vorlage), "ZeigeWert(\"%.*s\"; FormatiereTemp(\"{}\"; $2))", länge, inhalt);
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, (SSS_text_t){ vorlage, n }, aufruf);
}

// x/Name(a; b) wird zu Name(x; a; b)
static SSS_knoten_t*
als_routine(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* aufruf)
{
    SSS_knoten_t* ziel = e->Kind(lauf, aufruf, 0);
    if (e->Art(lauf, aufruf) != SSS_KNOTEN_AUSDRUCK_AUFRUF || e->Art(lauf, ziel) != SSS_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        return NULL;
    }
    SSS_knoten_t* teile = e->Eigener(lauf, SSS_ORT_AUSDRUCK, 0, TEXT(""));
    e->Anhängen(lauf, teile, e->Kind(lauf, ziel, 1));
    e->Anhängen(lauf, teile, e->Kind(lauf, ziel, 0));
    char vorlage[VORLAGE_MAX];
    int n = snprintf(vorlage, sizeof(vorlage), "$1($2");
    for (int64_t i = 1; i < e->Kinderzahl(lauf, aufruf) && n < VORLAGE_MAX - 16; ++i)
    {
        e->Anhängen(lauf, teile, e->Kind(lauf, aufruf, i));
        n += snprintf(vorlage + n, sizeof(vorlage) - (size_t)n, "; $%d", (int)i + 2);
    }
    n += snprintf(vorlage + n, sizeof(vorlage) - (size_t)n, ")");
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, (SSS_text_t){ vorlage, n }, teile);
}

static SSS_knoten_t*
einstellung(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    static const char anfang[] = "konf_";
    SSS_text_t name = e->Name(lauf, knoten);
    int64_t länge = (int64_t)sizeof(anfang) - 1;
    if (name.größe <= länge || name.größe > VORLAGE_MAX / 2 || memcmp(name.daten, anfang, (size_t)länge) != 0)
    {
        return NULL;
    }
    char vorlage[VORLAGE_MAX];
    int n = snprintf(vorlage, sizeof(vorlage), "Einstellung(\"%.*s\")", (int)(name.größe - länge), name.daten + länge);
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, (SSS_text_t){ vorlage, n }, NULL);
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_eingreifen(
    const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t fehler, SSS_knoten_t* knoten)
{
    if (zeitpunkt == SSS_VOR_PRÜFUNG)
    {
        return zeigen(e, lauf, knoten);
    }
    SSS_text_t links = e->Typname(lauf, e->Kind(lauf, knoten, 0));
    if (zeitpunkt == SSS_NACH_PRÜFUNG)
    {
        return ist(e->Zeichen(lauf, knoten), TEXT(":")) && ist(links, TEXT("G64"))
            ? e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("Teile($1; $2)"), knoten) : NULL;
    }
    switch (fehler)
    {
        case SSS_FEHLER_NAME:
            return einstellung(e, lauf, knoten);
        case SSS_FEHLER_EIGENSCHAFT:
            return als_routine(e, lauf, knoten);
        case SSS_FEHLER_OPERATOR:
            return ist(e->Zeichen(lauf, knoten), TEXT("+")) && ist(links, TEXT("Text"))
                ? e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("Verbunden($1; $2)"), knoten) : NULL;
        case SSS_FEHLER_UMWANDLUNG:
        {
            SSS_text_t typ = e->Typname(lauf, knoten);
            if (!ist(e->Zieltyp(lauf), TEXT("Text")) || (!ist(typ, TEXT("G32")) && !ist(typ, TEXT("G64"))))
            {
                return NULL;
            }
            // Der Knoten selbst soll in die Vorlage, nicht seine Kinder
            SSS_knoten_t* teile = e->Eigener(lauf, SSS_ORT_AUSDRUCK, 0, TEXT(""));
            e->Anhängen(lauf, teile, knoten);
            return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("FormatiereTemp(\"{}\"; $1)"), teile);
        }
        default:
            return NULL;
    }
}
