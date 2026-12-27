// Beispiel für einen Durchlauf in C: Teilen und Rest durch eine Zweierpotenz werden Schieben und UND (k/extensions.md)
//
// Bauen, von der Wurzel des Projekts aus:
//   Windows: clang -shared -fexec-charset=utf-8 -Iq/erw -o <Ordner>/teilen.dll d/erweiterungen/teilen.c
//   Linux:   clang -shared -fPIC -Iq/erw -o <Ordner>/teilen.so d/erweiterungen/teilen.c
//
// Benutzen: `sss --erweiterungen <Ordner> --durchlauf teilen --ir datei.sss`
//
// Er läuft nach der Optimierung: Erst dann ist zu sehen, welche Teiler feste Zahlen sind. Das Backend x64 macht dasselbe
// ohnehin beim Übersetzen; das Beispiel zeigt, wie man Befehle ersetzt
#include "sss_erweiterung.h"

#include <stdlib.h>

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Durchlauf(lauf, SSS_NACH_OPTIMIERUNG);
}

// Der Exponent, -1: keine Zweierpotenz
static int
exponent(uint64_t zahl)
{
    if (zahl == 0 || (zahl & (zahl - 1)) != 0)
    {
        return -1;
    }
    int erg = 0;
    while (zahl >>= 1)
    {
        erg += 1;
    }
    return erg;
}

static int
ist_vorzeichenlos(uint32_t typ)
{
    return typ == SSS_TYP_N8 || typ == SSS_TYP_N16 || typ == SSS_TYP_N32 || typ == SSS_TYP_N64;
}

static void
routine_ändern(const SSS_ersteller_t* e, SSS_lauf_t* lauf, int64_t routine, const SSS_routine_t* r)
{
    // Je Wert die feste Zahl darin, 0: keine. Ein Wert entsteht nur an einer Stelle
    uint64_t* fest = calloc((size_t)r->werte + 1, sizeof(uint64_t));
    SSS_befehl_t b;
    for (int64_t block = 0; fest != NULL && block < r->blöcke; ++block)
    {
        for (int64_t i = 0; e->Befehl(lauf, routine, block, i, &b); ++i)
        {
            if (b.art == SSS_BEFEHL_KONST_GANZ)
            {
                fest[b.ziel] = (uint64_t)b.zahl;
            }
        }
    }
    for (int64_t block = 0; fest != NULL && block < r->blöcke; ++block)
    {
        for (int64_t i = 0; e->Befehl(lauf, routine, block, i, &b); ++i)
        {
            if ((b.art != SSS_BEFEHL_DIV && b.art != SSS_BEFEHL_MOD) || !ist_vorzeichenlos(b.typ) || b.rechts >= r->werte)
            {
                continue;
            }
            int bits = exponent(fest[b.rechts]);
            if (bits < 0)
            {
                continue;
            }
            // Den Teiler lesen vielleicht noch andere, darum bekommt der Befehl eine eigene Zahl
            SSS_befehl_t zahl = sss_befehl(SSS_BEFEHL_KONST_GANZ, b.typ);
            zahl.ziel = e->NeuerWert(lauf, routine, b.typ);
            zahl.zahl = b.art == SSS_BEFEHL_DIV ? bits : (int64_t)(fest[b.rechts] - 1);
            SSS_befehl_t neu = sss_befehl(
                b.art == SSS_BEFEHL_DIV ? SSS_BEFEHL_SCHIEBEN_RECHTS : SSS_BEFEHL_BIT_UND, b.typ);
            neu.ziel = b.ziel;
            neu.links = b.links;
            neu.rechts = zahl.ziel;
            e->ErsetzeBefehl(lauf, routine, block, i, &neu, NULL);
            e->FügeBefehlEin(lauf, routine, block, i, &zahl, NULL);
            i += 1;
        }
    }
    free(fest);
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_durchlauf(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t zeitpunkt)
{
    (void)zeitpunkt; // angemeldet ist nur einer
    SSS_programm_t p;
    e->Programm(lauf, &p);
    for (int64_t i = 0; i < p.routinen; ++i)
    {
        SSS_routine_t r;
        if (e->Routine(lauf, i, &r))
        {
            routine_ändern(e, lauf, i, &r);
        }
    }
}
