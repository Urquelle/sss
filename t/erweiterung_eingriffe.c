// Erweiterung für t/erweiterung_prüfungen.c: greift überall ein, auch auf Weisen, die nicht gehen
#include "sss_erweiterung.h"
#include <string.h>
#define T(X) ((SSS_text_t){ X, (int64_t)sizeof(X) - 1 })
#define V(ORT, X, K) e->Vorlage(l, ORT, T(X), K)
#define A SSS_ORT_AUSDRUCK
#define N SSS_ORT_ANWEISUNG
SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }
SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)
{
    for (uint32_t z = SSS_VOR_PRÜFUNG; z <= SSS_NACH_PRÜFUNG; ++z)
    {
        e->Eingriff(l, z, SSS_KNOTEN_AUSDRUCK_AUFRUF);
        e->Eingriff(l, z, SSS_KNOTEN_ANWEISUNG_AUSGABE);
        e->Eingriff(l, z, SSS_KNOTEN_ANWEISUNG_DEKLARATION);
        e->Eingriff(l, z, SSS_KNOTEN_ANWEISUNG_ANNAHME);
        e->Eingriff(l, z, SSS_KNOTEN_ANWEISUNG_SPRUNG);
        e->Eingriff(l, z, SSS_KNOTEN_ANWEISUNG_BLOCK);
    }
    e->Eingriff(l, SSS_NACH_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_BINÄR);
    e->Eingriff(l, SSS_NACH_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_TEXT);
    e->Eingriff(l, SSS_VOR_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_BEZEICHNER);
    for (uint32_t f = SSS_FEHLER_NAME; f <= SSS_FEHLER_UMWANDLUNG; ++f) { e->Eingriff(l, SSS_STATT_FEHLER, f); }
}
static int ist(SSS_text_t a, const char* b) { return a.größe == (int64_t)strlen(b) && memcmp(a.daten, b, strlen(b)) == 0; }
static SSS_knoten_t* selbst(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* k)
{
    SSS_knoten_t* s = e->Eigener(l, A, 1, T("")); e->Anhängen(l, s, k); return s;
}
static SSS_knoten_t* aufruf(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* k, SSS_text_t n, int vor)
{
    SSS_knoten_t* x = e->Kind(l, k, 1);
    if (vor)
    {
        if (ist(n, "Kind")) { return x; }
        if (ist(n, "Selbst_zurück")) { return k; }
        if (ist(n, "Endlos")) { return V(A, "Endlos($2)", k); }
        if (ist(n, "Doppelt")) { return V(A, "$2 + $2", k); }
        if (ist(n, "Anweisung")) { return V(N, "#ausgabe 1.", k); }
        if (ist(n, "Eigen")) { return e->Eigener(l, A, 1, T("")); }
        if (ist(n, "Falsch")) { return V(A, "1 + )", k); }
        if (ist(n, "Fehlt3")) { return V(A, "$3", k); }
        if (ist(n, "Unbekannt")) { return V(A, "gibts_nicht + $2", k); }
        if (ist(n, "Typ")) { return e->Typname(l, k).größe == 0 && ist(e->Typname(l, x), "G32") ? V(A, "1", k) : V(A, "0", k); }
        if (ist(n, "Meldet")) { e->Melden(l, SSS_SCHWERE_WARNUNG, k, T("vorher gesehen")); }
        if (ist(n, "Feld")) { return ist(e->Typname(l, e->Kind(l, x, 1)), "") && ist(e->Typname(l, x), "G32") ? V(A, "7", k) : NULL; }
        return NULL;
    }
    if (ist(n, "Nach")) { return ist(e->Typname(l, k), "G32") && ist(e->Typname(l, x), "G32") ? V(A, "Nach($2) * 10", k) : NULL; }
    if (ist(n, "NachFalsch")) { return V(A, "»Text«", k); }
    if (ist(n, "NachMeldet")) { e->Melden(l, SSS_SCHWERE_WARNUNG, k, T("nachher gesehen")); }
    return NULL;
}
static SSS_knoten_t* fehler_(const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t f, SSS_knoten_t* k)
{
    SSS_text_t n = e->Name(l, k);
    if (f == SSS_FEHLER_NAME)
    {
        if (ist(n, "zwei")) { return V(A, "2", k); }
        if (ist(n, "kreis")) { return V(A, "kreis", k); }
        if (ist(n, "ich")) { return e->Vorlage(l, A, T("$1 + 1"), selbst(e, l, k)); }
        if (ist(n, "eigener_fehler")) { e->Melden(l, SSS_SCHWERE_FEHLER, k, T("so nicht")); }
        if (ist(n, "warnung_nur")) { e->Melden(l, SSS_SCHWERE_WARNUNG, k, T("nur gewarnt")); }
        if (ist(n, "text_statt_zahl")) { return V(A, "»8«", k); }
        if (e->Art(l, k) == SSS_KNOTEN_AUSDRUCK_EIGENSCHAFT) { return V(A, "$1/F", k); }
        return NULL;
    }
    if (f == SSS_FEHLER_EIGENSCHAFT)
    {
        if (e->Art(l, k) == SSS_KNOTEN_AUSDRUCK_AUFRUF)
        {
            SSS_knoten_t* ziel = e->Kind(l, k, 0);
            if (!ist(e->Name(l, e->Kind(l, ziel, 1)), "Fehlt") || !ist(e->Typname(l, e->Kind(l, k, 1)), "G32")) { return NULL; }
            SSS_knoten_t* s = selbst(e, l, e->Kind(l, ziel, 0)); e->Anhängen(l, s, e->Kind(l, k, 1));
            return V(A, "Da($1; $2)", s);
        }
        return ist(e->Name(l, e->Kind(l, k, 1)), "halb") ? V(A, "$1/a : 2", k) : NULL;
    }
    if (f == SSS_FEHLER_OPERATOR)
    {
        if (e->Art(l, k) == SSS_KNOTEN_AUSDRUCK_INDEX) { return V(A, "Da($1; $2)", k); }
        if (e->Art(l, k) == SSS_KNOTEN_AUSDRUCK_UNÄR) { return V(A, "$1/a", k); }
        return ist(e->Zeichen(l, k), "+") ? V(A, "Plus($1; $2)", k) : NULL;
    }
    if (ist(e->Zieltyp(l), "Punkt")) { return V(A, "AlsPunkt($1)", selbst(e, l, k)); }
    if (ist(e->Zieltyp(l), "Bool")) { return V(A, "$1 != 0", selbst(e, l, k)); }
    if (ist(e->Zieltyp(l), "G32") && ist(e->Typname(l, k), "Text")) { return V(A, "»noch ein Text«", k); }
    return NULL;
}
SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_eingreifen(
    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t z, uint32_t f, SSS_knoten_t* k)
{
    uint32_t art = e->Art(l, k);
    e->Weiter(l); e->Benutzt(l, T("x")); e->Eingriff(l, 1, 1); e->Lesen(l, A); e->Anhängen(l, NULL, NULL);
    if (e->Zieltyp(l).größe > 0 && f != SSS_FEHLER_UMWANDLUNG) { return NULL; }
    if (z == SSS_STATT_FEHLER) { return fehler_(e, l, f, k); }
    if (art == SSS_KNOTEN_AUSDRUCK_AUFRUF) { return aufruf(e, l, k, e->Name(l, e->Kind(l, k, 0)), z == SSS_VOR_PRÜFUNG); }
    if (art == SSS_KNOTEN_AUSDRUCK_BEZEICHNER) { return ist(e->Name(l, k), "um") ? V(A, "$1 + 1", selbst(e, l, k)) : NULL; }
    if (art == SSS_KNOTEN_AUSDRUCK_BINÄR) { return ist(e->Zeichen(l, k), "-%") ? V(A, "$1 - $2", k) : NULL; }
    if (art == SSS_KNOTEN_AUSDRUCK_TEXT)
    {
        return ist(e->Quelltext(l, k), "»neu«") ? V(A, "»alt«", k) : NULL;
    }
    SSS_text_t q = e->Quelltext(l, k), w = e->Quelltext(l, e->Kind(l, k, 0));
    if (art == SSS_KNOTEN_ANWEISUNG_AUSGABE)
    {
        if (z == SSS_VOR_PRÜFUNG) { return ist(w, "100") ? V(N, "{ #ausgabe 101. #ausgabe 102. }", k) : NULL; }
        return ist(w, "200") ? V(N, "{ x | G32 = $1. #ausgabe x + 1. }", k) : NULL;
    }
    if (art == SSS_KNOTEN_ANWEISUNG_DEKLARATION && ist(e->Name(l, k), z == SSS_VOR_PRÜFUNG ? "vorn" : "hinten"))
    {
        return V(N, "ersatz | G32 = 9.", k);
    }
    if (art == SSS_KNOTEN_ANWEISUNG_ANNAHME && z == SSS_NACH_PRÜFUNG) { return V(N, "annahme($1).", k); }
    if (art == SSS_KNOTEN_ANWEISUNG_SPRUNG && z == SSS_NACH_PRÜFUNG) { return V(N, "{ #ausgabe 300. }", k); }
    if (art == SSS_KNOTEN_ANWEISUNG_BLOCK && q.größe > 13 && memcmp(q.daten, "{ #ausgabe 1.", 13) == 0 && z == SSS_VOR_PRÜFUNG)
    {
        return V(N, "#ausgabe 2.", k);
    }
    return NULL;
}
