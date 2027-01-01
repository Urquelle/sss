// Übersetzer von Shadern nach HLSL (k/stdlib.md 7.5)
//
// Abbildung: `D32` → float, `G32`/`N32` → int/uint, `G64`/`N64` → ebenfalls 32 Bit, `Vek2/3/4` →
// float2/3/4, `D32x4`/`G32x4`/`N32x4` → float4/int4/uint4, `Maske[N32; 4]` → bool4, Schablonen → struct,
// Varianten ohne Nutzdaten → int, `Option[Vek4]` → struct. Zeiger gibt es nur als Parameter; sie werden zu
// `inout`. Jeder Aufruf landet erst in einer Variablen, damit die
// Reihenfolge wie in SSS bleibt und jeder Empfänger ein Ort ist.

#include "spf/hlsl.h"

#include "spf/fehler.h"
#include "spf/syntax.h"

#include <stdarg.h>
#include <stdio.h>
#include <string.h>

// --- Textpuffer ------------------------------------------------------------------------------------------

typedef struct HLSL_puffer_t
{
    char* daten;
    g64 länge;
    g64 platz;
} HLSL_puffer_t;

typedef struct HLSL_typ_t
{
    SEM_datentyp_t* datentyp;
    const char* name;
} HLSL_typ_t;

typedef struct HLSL_funktion_t
{
    g32 id;
    const char* name;
    w32 fertig; // sonst läuft die Übersetzung noch: ein Aufruf wäre Rekursion
} HLSL_funktion_t;

typedef struct HLSL_lokal_t
{
    const SEM_symbol_t* symbol;
    BIS_text_t name;
    const char* hlsl;
    w32 ist_shader_ego; // Schreiben darauf ist verboten
} HLSL_lokal_t;

typedef struct HLSL_t
{
    const SPF_hlsl_auftrag_t* auftrag;
    BIS_speicher_t* sp;
    HLSL_puffer_t typen;
    HLSL_puffer_t funktionen;
    BIS_SegmentFeld(HLSL_typ_t) typ_namen;
    BIS_SegmentFeld(HLSL_funktion_t) funktions_namen;

    // Die Routine, die gerade übersetzt wird
    HLSL_puffer_t* aus;
    g32 einzug;
    g32 routine;
    SEM_datentyp_t* rückgabe;
    BIS_SegmentFeld(HLSL_lokal_t) lokale;

    g32 nummer; // für eindeutige Namen
    w32 fehler;
    w32 option_vek4;
} HLSL_t;

static void
hlsl_anhängen(HLSL_t* h, HLSL_puffer_t* p, const char* text, g64 länge)
{
    if (p->länge + länge + 1 > p->platz)
    {
        g64 platz = p->platz > 0 ? p->platz * 2 : 256;
        while (platz < p->länge + länge + 1)
        {
            platz *= 2;
        }
        char* neu = h->sp->Anfordern(h->sp, platz);
        if (p->länge > 0)
        {
            memcpy(neu, p->daten, (size_t)p->länge);
        }
        p->daten = neu;
        p->platz = platz;
    }
    memcpy(p->daten + p->länge, text, (size_t)länge);
    p->länge += länge;
    p->daten[p->länge] = '\0';
}

static const char*
hlsl_vformat(HLSL_t* h, const char* format, va_list argumente)
{
    va_list kopie;
    va_copy(kopie, argumente);
    int länge = vsnprintf(NULL, 0, format, kopie);
    va_end(kopie);
    char* erg = h->sp->Anfordern(h->sp, (g64)länge + 1);
    vsnprintf(erg, (size_t)länge + 1, format, argumente);
    return erg;
}

static const char*
hlsl_format(HLSL_t* h, const char* format, ...)
{
    va_list argumente;
    va_start(argumente, format);
    const char* erg = hlsl_vformat(h, format, argumente);
    va_end(argumente);
    return erg;
}

static void
hlsl_schreibe(HLSL_t* h, HLSL_puffer_t* p, const char* format, ...)
{
    va_list argumente;
    va_start(argumente, format);
    const char* text = hlsl_vformat(h, format, argumente);
    va_end(argumente);
    hlsl_anhängen(h, p, text, (g64)strlen(text));
}

// Eine Zeile in der laufenden Routine
static void
hlsl_zeile(HLSL_t* h, const char* format, ...)
{
    va_list argumente;
    va_start(argumente, format);
    const char* text = hlsl_vformat(h, format, argumente);
    va_end(argumente);
    for (g32 i = 0; i < h->einzug; ++i)
    {
        hlsl_anhängen(h, h->aus, "    ", 4);
    }
    hlsl_anhängen(h, h->aus, text, (g64)strlen(text));
    hlsl_anhängen(h, h->aus, "\n", 1);
}

static const char*
hlsl_fehler(HLSL_t* h, const SYN_knoten_t* knoten, const char* format, ...)
{
    if (!h->fehler)
    {
        va_list argumente;
        va_start(argumente, format);
        const char* grund = hlsl_vformat(h, format, argumente);
        va_end(argumente);
        const char* text = hlsl_format(h, "Shader '%.*s' lässt sich nicht nach HLSL übersetzen: %s",
            (int)h->auftrag->shader->symbol->name.größe, h->auftrag->shader->symbol->name.daten, grund);
        SPF_fehler_t* f = spf_fehler(h->sp, bis_text((char*)text), SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
        spf_diagnostik_melden_fehler(h->sp, h->auftrag->diagnostik,
            knoten != NULL ? knoten->spanne : h->auftrag->spanne, f);
        h->fehler = true;
    }
    return "0";
}

// HLSL kennt nur ASCII-Namen
static const char*
hlsl_name(HLSL_t* h, const char* vorne, BIS_text_t name)
{
    HLSL_puffer_t p = {0};
    hlsl_anhängen(h, &p, vorne, (g64)strlen(vorne));
    for (g64 i = 0; i < name.größe; ++i)
    {
        unsigned char c = (unsigned char)name.daten[i];
        if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_')
        {
            hlsl_anhängen(h, &p, name.daten + i, 1);
        }
        else if (c == 0xC3 && i + 1 < name.größe)
        {
            unsigned char z = (unsigned char)name.daten[++i];
            const char* ersatz = z == 0xA4 ? "ae" : z == 0xB6 ? "oe" : z == 0xBC ? "ue" : z == 0x84 ? "Ae" :
                                 z == 0x96 ? "Oe" : z == 0x9C ? "Ue" : z == 0x9F ? "ss" : "x";
            hlsl_anhängen(h, &p, ersatz, (g64)strlen(ersatz));
        }
        else if (i + 2 < name.größe && memcmp(name.daten + i, "ẞ", 3) == 0)
        {
            hlsl_anhängen(h, &p, "SS", 2);
            i += 2;
        }
        else
        {
            hlsl_anhängen(h, &p, "_", 1);
        }
    }
    return p.daten != NULL ? p.daten : "";
}

// --- Typen -----------------------------------------------------------------------------------------------

static const char* hlsl_typ(HLSL_t* h, SEM_datentyp_t* dt, const SYN_knoten_t* ort);

static w32
hlsl_ist_mitgeliefert(const SEM_datentyp_t* dt)
{
    return dt != NULL && dt->deklaration != NULL && spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dt->deklaration->spanne.von));
}

static w32
hlsl_heißt(const SEM_datentyp_t* dt, const char* name)
{
    return dt != NULL && dt->art == SPF_DATENTYP_ART_SCHABLONE && dt->symbol != NULL &&
           bis_text_ist_gleich(dt->symbol->name, bis_text((char*)name)) && hlsl_ist_mitgeliefert(dt);
}

// 2, 3 oder 4 für die Vektoren aus std/mathe, sonst 0
static g32
hlsl_vektor(const SEM_datentyp_t* dt)
{
    return hlsl_heißt(dt, "Vek2") ? 2 : hlsl_heißt(dt, "Vek3") ? 3 : hlsl_heißt(dt, "Vek4") ? 4 : 0;
}

// Wie viele Nutzdaten-Einträge: 0 = Variante ohne Nutzdaten (int), 1 = `Option[Vek4]`, -1 = anderes
static g32
hlsl_variante_art(SEM_datentyp_t* dt)
{
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_VARIANTE)
    {
        return -1;
    }
    if (!dt->variante.hat_payload)
    {
        return dt->größe <= 8 ? 0 : -1;
    }
    if (bis_feld_anzahl(dt->variante.einträge) != 2)
    {
        return -1;
    }
    SEM_datentyp_variante_eintrag_t* nichts = bis_feld_zgr_element(dt->variante.einträge, 0);
    SEM_datentyp_variante_eintrag_t* etwas = bis_feld_zgr_element(dt->variante.einträge, 1);
    return bis_text_ist_gleich(nichts->name, bis_text("Nichts")) && bis_text_ist_gleich(etwas->name, bis_text("Etwas")) &&
           hlsl_vektor(sem_datentyp_voll(etwas->einzel_typ)) == 4 ? 1 : -1;
}

static const char*
hlsl_typ_suchen(HLSL_t* h, const SEM_datentyp_t* dt)
{
    for (n64 i = 0; i < bis_sf_anzahl(&h->typ_namen); ++i)
    {
        HLSL_typ_t* t = bis_sf_element(&h->typ_namen, i);
        if (t->datentyp == dt ||
            (t->datentyp->deklaration == dt->deklaration &&
             bis_text_ist_gleich(t->datentyp->monomorph_name, dt->monomorph_name)))
        {
            return t->name;
        }
    }
    return NULL;
}

// `Typ name` bzw. bei Feldern `Typ name[n][m]`
static const char*
hlsl_deklaration(HLSL_t* h, SEM_datentyp_t* dt, const char* name, const SYN_knoten_t* ort)
{
    const char* klammern = "";
    while (dt != NULL && dt->art == SPF_DATENTYP_ART_FELD)
    {
        if (dt->feld.anzahl <= 0)
        {
            return hlsl_fehler(h, ort, "Sichten '[]T' und leere Felder gibt es im Shader nicht.");
        }
        klammern = hlsl_format(h, "%s[%lld]", klammern, (long long)dt->feld.anzahl);
        dt = dt->feld.basis;
    }
    return hlsl_format(h, "%s %s%s", hlsl_typ(h, dt, ort), name, klammern);
}

static const char*
hlsl_schablone(HLSL_t* h, SEM_datentyp_t* dt, const SYN_knoten_t* ort)
{
    const char* bekannt = hlsl_typ_suchen(h, dt);
    if (bekannt != NULL)
    {
        return bekannt;
    }
    if (dt->ist_undurchsichtig || dt->ist_umgebung || dt->symbol == NULL)
    {
        return hlsl_fehler(h, ort, "Diesen Typ gibt es im Shader nicht.");
    }
    const char* name = hlsl_name(h, hlsl_format(h, "T%d_", h->nummer++), dt->symbol->name);
    HLSL_typ_t eintrag = {.datentyp = dt, .name = name};
    bis_sf_hinzufügen(h->sp, &h->typ_namen, eintrag);

    w32 fragment = hlsl_heißt(dt, "Fragmenteingabe");
    HLSL_puffer_t felder = {0};
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        if (fragment && bis_text_ist_gleich(e->name, bis_text("plätze")))
        {
            continue; // die Texturen sind auf der Grafikkarte keine Werte; `Abtaste` liest sie
        }
        hlsl_schreibe(h, &felder, "    %s;\n", hlsl_deklaration(h, e->datentyp, hlsl_name(h, "f_", e->name), ort));
    }
    hlsl_schreibe(h, &h->typen, "struct %s\n{\n%s};\n", name, felder.länge > 0 ? felder.daten : "    uint sss_leer;\n");
    return name;
}

// `float4`, `int4`, `uint4` oder für Masken `bool4`; NULL, wenn die Grafikkarte dieses Bündel nicht kennt
static const char*
hlsl_bündel(const SEM_datentyp_t* dt)
{
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_BÜNDEL || dt->bündel.anzahl != 4 || dt->bündel.basis->größe != 4)
    {
        return NULL;
    }
    return dt->bündel.ist_maske ? "bool4"
         : dt->bündel.basis->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ? "float4"
         : sem_datentyp_ist_vorzeichenlos(dt->bündel.basis) ? "uint4" : "int4";
}

static const char*
hlsl_typ(HLSL_t* h, SEM_datentyp_t* dt, const SYN_knoten_t* ort)
{
    dt = sem_datentyp_voll(dt);
    if (dt == NULL)
    {
        return hlsl_fehler(h, ort, "Der Typ ist unbekannt.");
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
            if (dt->größe == 4 || dt->größe == 8)
            {
                return sem_datentyp_ist_vorzeichenlos(dt) ? "uint" : "int";
            }
            // Ein Literal ohne eigenen Typ
            if ((dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
            {
                return "int";
            }
            return hlsl_fehler(h, ort, "Ganzzahlen mit 8, 16 und 128 Bit gibt es im Shader nicht.");
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            if (dt->größe <= 4 || (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
            {
                return "float";
            }
            return hlsl_fehler(h, ort, "'D64' gibt es im Shader nicht; verwende 'D32'.");
        case SPF_DATENTYP_ART_BOOL:
            return "bool";
        case SPF_DATENTYP_ART_EINHEIT:
            return "void";
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            g32 n = hlsl_vektor(dt);
            return n > 0 ? hlsl_format(h, "float%d", n) : hlsl_schablone(h, dt, ort);
        }
        case SPF_DATENTYP_ART_VEREINIGUNG:
            return hlsl_fehler(h, ort, "Vereinigungen gibt es im Shader nicht.");
        case SPF_DATENTYP_ART_VARIANTE:
            if (hlsl_variante_art(dt) == 0)
            {
                return "int";
            }
            if (hlsl_variante_art(dt) == 1)
            {
                h->option_vek4 = true;
                return "sss_option";
            }
            return hlsl_fehler(h, ort, "Varianten mit Nutzdaten gibt es im Shader nur als 'Option[Vek4]'.");
        case SPF_DATENTYP_ART_ZEIGER:
            return hlsl_fehler(h, ort, "Zeiger gibt es im Shader nur als Parameter ('ego', 'ein').");
        case SPF_DATENTYP_ART_TEXT:
            return hlsl_fehler(h, ort, "'Text' gibt es im Shader nicht.");
        case SPF_DATENTYP_ART_FELD:
            return hlsl_fehler(h, ort, "Ein Feld kann im Shader kein Ergebnis einer Routine sein.");
        case SPF_DATENTYP_ART_DYN:
            return hlsl_fehler(h, ort, "'*dyn' gibt es im Shader nicht.");
        case SPF_DATENTYP_ART_BÜNDEL:
        {
            const char* name = hlsl_bündel(dt);
            return name != NULL ? name
                : hlsl_fehler(h, ort, "Im Shader gibt es nur Bündel mit vier Bahnen zu 32 Bit: 'D32x4', 'G32x4' und 'N32x4'.");
        }
        default:
            return hlsl_fehler(h, ort, "Diesen Typ gibt es im Shader nicht.");
    }
}

// --- Konstanten ------------------------------------------------------------------------------------------

static const char*
hlsl_gleitzahl(HLSL_t* h, d64 wert)
{
    const char* t = hlsl_format(h, "%.9g", wert);
    if (strstr(t, "inf") != NULL)
    {
        return wert > 0 ? "(1.0 / 0.0)" : "(-1.0 / 0.0)";
    }
    if (strstr(t, "nan") != NULL)
    {
        return "(0.0 / 0.0)";
    }
    if (strchr(t, '.') == NULL && strchr(t, 'e') == NULL)
    {
        t = hlsl_format(h, "%s.0", t);
    }
    return wert < 0 ? hlsl_format(h, "(%s)", t) : t;
}

static const char*
hlsl_ganzzahl(HLSL_t* h, g64 wert, SEM_datentyp_t* dt, const SYN_knoten_t* ort)
{
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
    {
        return hlsl_gleitzahl(h, (d64)wert);
    }
    w32 vorzeichenlos = dt != NULL && sem_datentyp_ist_vorzeichenlos(dt);
    if (vorzeichenlos ? (n64)wert > 0xFFFFFFFFULL : (wert > 2147483647LL || wert < -2147483648LL))
    {
        return hlsl_fehler(h, ort, "Die Konstante passt nicht in 32 Bit.");
    }
    if (vorzeichenlos)
    {
        return hlsl_format(h, "%lluu", (unsigned long long)wert);
    }
    if (wert == -2147483648LL)
    {
        return "(-2147483647 - 1)";
    }
    return wert < 0 ? hlsl_format(h, "(int)(%lld)", (long long)wert) : hlsl_format(h, "%lld", (long long)wert);
}

// Ein zur Erstellungszeit berechneter Knoten als Literal, sonst NULL
static const char*
hlsl_konstante(HLSL_t* h, const SYN_knoten_t* k, SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        dt = k->datentyp;
    }
    if (dt == NULL)
    {
        return NULL;
    }
    if (k->ist_konstante_bekannt)
    {
        if (k->konstanten_anzahl == 1 && (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL || dt->art == SPF_DATENTYP_ART_BOOL ||
                                          dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL))
        {
            const SYN_konstante_t* c = &k->konstanten[0];
            if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
            {
                return hlsl_gleitzahl(h, c->dezimal);
            }
            return dt->art == SPF_DATENTYP_ART_BOOL ? (c->ganz != 0 ? "true" : "false") : hlsl_ganzzahl(h, c->ganz, dt, k);
        }
        return NULL;
    }
    if (k->wert == NULL)
    {
        return NULL;
    }
    switch (k->wert->art)
    {
        case BIS_WERT_ART_GANZZAHL:
            return hlsl_ganzzahl(h, k->wert->wert_g64, dt, k);
        case BIS_WERT_ART_DEZIMALZAHL:
            return hlsl_gleitzahl(h, k->wert->wert_d64);
        case BIS_WERT_ART_WAHRHEITSWERT:
            return k->wert->wert_w32 ? "true" : "false";
        default:
            return NULL;
    }
}

// --- Namen -----------------------------------------------------------------------------------------------

static HLSL_lokal_t*
hlsl_lokal_suchen(HLSL_t* h, const SEM_symbol_t* symbol, BIS_text_t name)
{
    for (n64 i = bis_sf_anzahl(&h->lokale); i > 0; --i)
    {
        HLSL_lokal_t* l = bis_sf_element(&h->lokale, i - 1);
        if (symbol != NULL && l->symbol == symbol)
        {
            return l;
        }
    }
    for (n64 i = bis_sf_anzahl(&h->lokale); i > 0; --i)
    {
        HLSL_lokal_t* l = bis_sf_element(&h->lokale, i - 1);
        if (name.größe > 0 && bis_text_ist_gleich(l->name, name))
        {
            return l;
        }
    }
    return NULL;
}

static const char*
hlsl_lokal(HLSL_t* h, const SEM_symbol_t* symbol, BIS_text_t name)
{
    HLSL_lokal_t l = {
        .symbol = symbol,
        .name = name,
        .hlsl = hlsl_name(h, hlsl_format(h, "v%d_", h->nummer++), name),
    };
    bis_sf_hinzufügen(h->sp, &h->lokale, l);
    return l.hlsl;
}

// --- Ausdrücke -------------------------------------------------------------------------------------------

static const char* hlsl_ausdruck(HLSL_t* h, SYN_knoten_t* k, SEM_datentyp_t* erwartet);
static const char* hlsl_aufruf(HLSL_t* h, SYN_knoten_t* k);
static void hlsl_anweisung(HLSL_t* h, SYN_knoten_t* k);
static const HLSL_funktion_t* hlsl_funktion(HLSL_t* h, const SPF_hlsl_routine_t* routine, const SYN_knoten_t* ort);

// Ein neuer Wert: genullt, dazu die Standardwerte der Felder
static void
hlsl_standards(HLSL_t* h, SEM_datentyp_t* dt, const char* ort, const SYN_knoten_t* knoten)
{
    dt = sem_datentyp_voll(dt);
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_SCHABLONE || hlsl_vektor(dt) > 0 || hlsl_heißt(dt, "Fragmenteingabe"))
    {
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        const char* feld = hlsl_format(h, "%s.%s", ort, hlsl_name(h, "f_", e->name));
        if (e->standard != NULL)
        {
            hlsl_zeile(h, "%s = %s;", feld, hlsl_ausdruck(h, e->standard, e->datentyp));
        }
        else
        {
            hlsl_standards(h, e->datentyp, feld, knoten);
        }
    }
}

// Neue Variable vom Typ `dt`, genullt samt Standardwerten
static const char*
hlsl_neu(HLSL_t* h, SEM_datentyp_t* dt, const char* name, const SYN_knoten_t* ort)
{
    const char* dekl = hlsl_deklaration(h, dt, name, ort);
    const char* klammer = strchr(dekl, '[');
    if (klammer != NULL)
    {
        SEM_datentyp_t* basis = dt;
        while (basis->art == SPF_DATENTYP_ART_FELD)
        {
            basis = basis->feld.basis;
        }
        hlsl_zeile(h, "%s = (%s%s)0;", dekl, hlsl_typ(h, basis, ort), klammer);
        return name;
    }
    hlsl_zeile(h, "%s = (%s)0;", dekl, hlsl_typ(h, dt, ort));
    hlsl_standards(h, dt, name, ort);
    return name;
}

static const char*
hlsl_temp(HLSL_t* h, SEM_datentyp_t* dt, const char* wert, const SYN_knoten_t* ort)
{
    const char* name = hlsl_format(h, "t%d", h->nummer++);
    hlsl_zeile(h, "%s = %s;", hlsl_deklaration(h, dt, name, ort), wert);
    return name;
}

// Typ eines Ausdrucks; ein Literal ohne eigenen Typ nimmt den erwarteten an
static SEM_datentyp_t*
hlsl_ausdruck_typ(const SYN_knoten_t* k, SEM_datentyp_t* erwartet)
{
    SEM_datentyp_t* dt = k->datentyp;
    if (dt == NULL || (erwartet != NULL && (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0))
    {
        dt = erwartet;
    }
    return sem_datentyp_voll(dt);
}

static SYN_knoten_t*
hlsl_ohne_klammern(SYN_knoten_t* k)
{
    while (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        k = k->ausdruck->klammer.ausdruck;
    }
    return k;
}

// Der Ort, den ein Ausdruck benennt, oder NULL
static const char*
hlsl_ort(HLSL_t* h, SYN_knoten_t* k)
{
    k = hlsl_ohne_klammern(k);
    if (k == NULL)
    {
        return NULL;
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        HLSL_lokal_t* l = hlsl_lokal_suchen(h, k->symbol, SynAusdr_Text(k).wert);
        return l != NULL ? l->hlsl : NULL;
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_UNÄR && k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
    {
        return hlsl_ort(h, k->ausdruck->unär.ausdruck);
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        SYN_knoten_t* basis = k->ausdruck->eigenschaft.basis;
        const char* b = hlsl_ort(h, basis);
        if (b == NULL || k->ausdruck->eigenschaft.eigenschaft == NULL)
        {
            return NULL;
        }
        SEM_datentyp_t* bdt = basis->datentyp;
        if (bdt != NULL && bdt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            bdt = bdt->zeiger.basis;
        }
        bdt = sem_datentyp_voll(bdt);
        BIS_text_t name = SynAusdr_Text(k->ausdruck->eigenschaft.eigenschaft).wert;
        if (hlsl_heißt(bdt, "Fragmenteingabe") && bis_text_ist_gleich(name, bis_text("plätze")))
        {
            return hlsl_fehler(h, k, "Die Texturplätze liest im Shader nur 'ein/Abtaste'.");
        }
        return hlsl_format(h, "%s.%s", b, hlsl_vektor(bdt) > 0 ? hlsl_name(h, "", name) : hlsl_name(h, "f_", name));
    }
    if (syn_ist_teilsicht(k))
    {
        return hlsl_fehler(h, k, "Teilsichten gibt es im Shader nicht.");
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_INDEX && k->ausdruck->index.index_methode == NULL)
    {
        const char* b = hlsl_ort(h, k->ausdruck->index.basis);
        if (b == NULL)
        {
            return NULL;
        }
        const char* i = hlsl_ausdruck(h, k->ausdruck->index.index, NULL);
        return hlsl_format(h, "%s[%s]", b, i);
    }
    return NULL;
}

// Wurzelt der Ort im `ego` des Shaders? Dann darf man nicht hineinschreiben.
static w32
hlsl_ist_uniform(HLSL_t* h, SYN_knoten_t* k)
{
    k = hlsl_ohne_klammern(k);
    while (k != NULL)
    {
        if (k->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
        {
            k = hlsl_ohne_klammern(k->ausdruck->eigenschaft.basis);
        }
        else if (k->art == AST_KNOTEN_AUSDRUCK_INDEX)
        {
            k = hlsl_ohne_klammern(k->ausdruck->index.basis);
        }
        else if (k->art == AST_KNOTEN_AUSDRUCK_UNÄR)
        {
            k = hlsl_ohne_klammern(k->ausdruck->unär.ausdruck);
        }
        else
        {
            break;
        }
    }
    if (k == NULL || k->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return false;
    }
    HLSL_lokal_t* l = hlsl_lokal_suchen(h, k->symbol, SynAusdr_Text(k).wert);
    return l != NULL && l->ist_shader_ego;
}

static const char*
hlsl_kompositum(HLSL_t* h, SYN_knoten_t* k, SEM_datentyp_t* dt)
{
    BIS_feld_t eigenschaften = k->ausdruck->kompositum.eigenschaften;
    g32 anzahl = bis_feld_anzahl(eigenschaften);
    dt = sem_datentyp_voll(dt);
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = sem_datentyp_voll(dt->zeiger.basis);
    }
    if (dt == NULL)
    {
        return hlsl_fehler(h, k, "Der Typ des Kompositums ist unbekannt.");
    }

    g32 vektor = hlsl_vektor(dt);
    if (vektor > 0)
    {
        const char* teile[4] = {"0.0", "0.0", "0.0", "0.0"};
        static const char* const namen[4] = {"x", "y", "z", "w"};
        for (g32 i = 0; i < anzahl; ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(eigenschaften, i);
            g32 stelle = i;
            for (g32 n = 0; e->ist_benamt && n < 4; ++n)
            {
                if (bis_text_ist_gleich(e->name, bis_text((char*)namen[n])))
                {
                    stelle = n;
                }
            }
            if (stelle < vektor)
            {
                SEM_datentyp_schablone_eigenschaft_t* f = bis_feld_zgr_element(dt->schablone.eigenschaften, stelle);
                teile[stelle] = hlsl_ausdruck(h, e->ausdruck, f->datentyp);
            }
        }
        return vektor == 2 ? hlsl_format(h, "float2(%s, %s)", teile[0], teile[1])
             : vektor == 3 ? hlsl_format(h, "float3(%s, %s, %s)", teile[0], teile[1], teile[2])
             : hlsl_format(h, "float4(%s, %s, %s, %s)", teile[0], teile[1], teile[2], teile[3]);
    }

    if (dt->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        const char* typ = hlsl_typ(h, dt, k);
        const char* bahnen[4];
        for (g32 i = 0; i < 4 && anzahl == 4; ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(eigenschaften, i);
            bahnen[i] = hlsl_temp(h, dt->bündel.basis, hlsl_ausdruck(h, e->ausdruck, dt->bündel.basis), e->ausdruck);
        }
        return anzahl == 4 ? hlsl_format(h, "%s(%s, %s, %s, %s)", typ, bahnen[0], bahnen[1], bahnen[2], bahnen[3])
                           : hlsl_format(h, "((%s)0)", typ);
    }

    if (dt->art != SPF_DATENTYP_ART_SCHABLONE && dt->art != SPF_DATENTYP_ART_FELD)
    {
        return hlsl_fehler(h, k, "Dieses Kompositum lässt sich nicht übersetzen.");
    }
    // Erst alle Werte, dann das Ziel: das Literal darf das Ziel lesen
    const char** werte = h->sp->Anfordern(h->sp, (g64)(anzahl > 0 ? anzahl : 1) * (g64)sizeof(char*));
    const char** stellen = h->sp->Anfordern(h->sp, (g64)(anzahl > 0 ? anzahl : 1) * (g64)sizeof(char*));
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(eigenschaften, i);
        SEM_datentyp_t* edt = NULL;
        if (dt->art == SPF_DATENTYP_ART_FELD)
        {
            edt = dt->feld.basis;
            stellen[i] = hlsl_format(h, "[%d]", i);
        }
        else
        {
            SEM_datentyp_schablone_eigenschaft_t* f = NULL;
            for (g32 n = 0; e->ist_benamt && n < bis_feld_anzahl(dt->schablone.eigenschaften); ++n)
            {
                SEM_datentyp_schablone_eigenschaft_t* c = bis_feld_zgr_element(dt->schablone.eigenschaften, n);
                if (bis_text_ist_gleich(c->name, e->name))
                {
                    f = c;
                }
            }
            if (!e->ist_benamt && i < bis_feld_anzahl(dt->schablone.eigenschaften))
            {
                f = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
            }
            if (f == NULL)
            {
                return hlsl_fehler(h, k, "Dieses Kompositum lässt sich nicht übersetzen.");
            }
            edt = f->datentyp;
            stellen[i] = hlsl_format(h, ".%s", hlsl_name(h, "f_", f->name));
        }
        werte[i] = hlsl_temp(h, edt, hlsl_ausdruck(h, e->ausdruck, edt), e->ausdruck);
    }
    const char* name = hlsl_neu(h, dt, hlsl_format(h, "t%d", h->nummer++), k);
    for (g32 i = 0; i < anzahl; ++i)
    {
        hlsl_zeile(h, "%s%s = %s;", name, stellen[i], werte[i]);
    }
    return name;
}

static const char*
hlsl_variante_wert(HLSL_t* h, SYN_knoten_t* k, SEM_datentyp_t* dt, BIS_text_t name, SYN_knoten_t* nutzdaten)
{
    g32 art = hlsl_variante_art(dt);
    if (art == 1)
    {
        h->option_vek4 = true;
        if (nutzdaten == NULL)
        {
            return "sss_nichts()";
        }
        SEM_datentyp_variante_eintrag_t* etwas = bis_feld_zgr_element(dt->variante.einträge, 1);
        return hlsl_format(h, "sss_etwas(%s)", hlsl_ausdruck(h, nutzdaten, etwas->einzel_typ));
    }
    if (art == 0 && nutzdaten == NULL)
    {
        g32 index = sem_datentyp_variante_suchen(dt, name);
        if (index >= 0)
        {
            SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, index);
            return hlsl_format(h, "%lld", (long long)e->tag);
        }
    }
    return hlsl_fehler(h, k, "Diese Variante gibt es im Shader nicht.");
}

static const char*
hlsl_operator(g32 op, w32 gleit)
{
    switch (op)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:
        case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:        return "+";
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:
        case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:        return "-";
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:
        case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:        return "*";
        case AST_AUSDRUCK_BINÄR_DIVISION:           return "/";
        case AST_AUSDRUCK_BINÄR_MODULO:             return gleit ? NULL : "%";
        case AST_AUSDRUCK_BINÄR_GLEICH:             return "==";
        case AST_AUSDRUCK_BINÄR_UNGLEICH:           return "!=";
        case AST_AUSDRUCK_BINÄR_KLEINER:            return "<";
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:     return "<=";
        case AST_AUSDRUCK_BINÄR_GRÖẞER:             return ">";
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:      return ">=";
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS:  return "<<";
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS: return ">>";
        default:                                    return "?";
    }
}

static const SPF_hlsl_routine_t*
hlsl_ziel(HLSL_t* h, const SYN_knoten_t* k)
{
    for (n64 i = 0; i < bis_sf_anzahl(h->auftrag->aufrufe); ++i)
    {
        const SPF_hlsl_aufruf_t* a = bis_sf_element(h->auftrag->aufrufe, i);
        if (a->knoten == k && a->aufrufer == h->routine)
        {
            for (n64 r = 0; r < bis_sf_anzahl(h->auftrag->routinen); ++r)
            {
                const SPF_hlsl_routine_t* routine = bis_sf_element(h->auftrag->routinen, r);
                if (routine->id == a->ziel)
                {
                    return routine;
                }
            }
            return NULL;
        }
    }
    return NULL;
}

// Argument für einen Zeigerparameter: der benannte Ort, sonst eine Variable mit dem Wert
static const char*
hlsl_argument_ort(HLSL_t* h, SYN_knoten_t* arg, SEM_datentyp_t* basis)
{
    SYN_knoten_t* a = hlsl_ohne_klammern(arg);
    if (a->art == AST_KNOTEN_AUSDRUCK_UNÄR && a->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE)
    {
        a = hlsl_ohne_klammern(a->ausdruck->unär.ausdruck);
    }
    // `anzahl * vek` mit `impl … für D32`: die Ganzzahl braucht erst den Typ des Parameters
    w32 andere_zahl = basis != NULL && a->datentyp != NULL && a->datentyp->art != SPF_DATENTYP_ART_ZEIGER &&
        (basis->art == SPF_DATENTYP_ART_GANZE_ZAHL || basis->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL) &&
        (a->datentyp->art != basis->art || a->datentyp->größe != basis->größe);
    const char* ort = andere_zahl ? NULL : hlsl_ort(h, a);
    if (ort != NULL)
    {
        return ort;
    }
    return hlsl_temp(h, basis, hlsl_ausdruck(h, a, basis), a);
}

// Ruf der Routine `ziel` mit `empfänger` (oder NULL) und den Argumenten; liefert die Variable mit dem Ergebnis
static const char*
hlsl_rufe(HLSL_t* h, const SPF_hlsl_routine_t* ziel, SYN_knoten_t* empfänger, SYN_knoten_t** argumente,
    g32 anzahl, const SYN_knoten_t* k)
{
    SYN_deklaration_t* dekl = ziel->dekl->deklaration;
    SYN_knoten_t* r = dekl->routine.ausdruck;
    if (dekl->ist_fremd || r == NULL)
    {
        return hlsl_fehler(h, k, "'fremd'-Routinen gibt es im Shader nicht.");
    }
    SYN_knoten_t* namensknoten = bis_feld_zgr_element(dekl->namen, 0);
    BIS_text_t name = SynAusdr_Text(namensknoten).wert;
    BIS_feld_t parameter = r->ausdruck->routine.parameter;
    g32 p_anz = bis_feld_anzahl(parameter);
    g32 eingebaut = r->ausdruck->routine.eingebaut;
    if (eingebaut == SYN_EINGEBAUT_PANIK)
    {
        return ""; // auf der Grafikkarte gibt es keine Panik
    }

    SYN_knoten_t** alle = h->sp->Anfordern(h->sp, (g64)(p_anz > 0 ? p_anz : 1) * (g64)sizeof(SYN_knoten_t*));
    g32 n = 0;
    if (empfänger != NULL && n < p_anz)
    {
        alle[n++] = empfänger;
    }
    for (g32 i = 0; i < anzahl && n < p_anz; ++i)
    {
        alle[n++] = argumente[i];
    }
    if (n != p_anz)
    {
        return hlsl_fehler(h, k, "Dieser Aufruf lässt sich nicht übersetzen.");
    }

    SEM_datentyp_t** typen = h->sp->Anfordern(h->sp, (g64)(p_anz > 0 ? p_anz : 1) * (g64)sizeof(SEM_datentyp_t*));
    for (g32 i = 0; i < p_anz; ++i)
    {
        SYN_knoten_t* pk = bis_feld_zgr_element(parameter, i);
        SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
        SEM_symbol_t* s = pk->symbol != NULL ? pk->symbol : pn->symbol;
        typen[i] = sem_datentyp_voll(s != NULL && s->datentyp != NULL ? s->datentyp : pk->datentyp);
    }

    const char** werte = h->sp->Anfordern(h->sp, (g64)(p_anz > 0 ? p_anz : 1) * (g64)sizeof(char*));
    w32 abtaste = p_anz == 3 && bis_text_ist_gleich(name, bis_text("Abtaste")) && typen[0] != NULL &&
        typen[0]->art == SPF_DATENTYP_ART_ZEIGER && hlsl_heißt(sem_datentyp_voll(typen[0]->zeiger.basis), "Fragmenteingabe");
    for (g32 i = abtaste ? 1 : 0; i < p_anz; ++i)
    {
        SEM_datentyp_t* pdt = typen[i];
        werte[i] = pdt != NULL && pdt->art == SPF_DATENTYP_ART_ZEIGER
            ? hlsl_argument_ort(h, alle[i], pdt->zeiger.basis)
            : hlsl_temp(h, pdt, hlsl_ausdruck(h, alle[i], pdt), alle[i]);
    }

    SEM_datentyp_t* rdt = ziel->datentyp != NULL ? sem_datentyp_voll(ziel->datentyp->routine.rückgabe) : NULL;
    w32 ohne_wert = rdt == NULL || rdt->art == SPF_DATENTYP_ART_EINHEIT;
    if (abtaste)
    {
        return hlsl_temp(h, rdt, hlsl_format(h, "sss_t[%s].SampleLevel(sss_s[%s], %s, 0.0)", werte[1], werte[1], werte[2]), k);
    }
    if (ziel->datentyp != NULL && bis_feld_anzahl(ziel->datentyp->routine.rückgaben) > 1)
    {
        return hlsl_fehler(h, k, "Mehrere Rückgabewerte gibt es im Shader nicht.");
    }

    if (eingebaut != SYN_EINGEBAUT_KEINE)
    {
        const char* funktion = NULL;
        switch (eingebaut)
        {
            case SYN_EINGEBAUT_WURZEL: funktion = "sqrt"; break;
            case SYN_EINGEBAUT_SIN:    funktion = "sin"; break;
            case SYN_EINGEBAUT_KOS:    funktion = "cos"; break;
            case SYN_EINGEBAUT_TAN:    funktion = "tan"; break;
            case SYN_EINGEBAUT_ASIN:   funktion = "asin"; break;
            case SYN_EINGEBAUT_AKOS:   funktion = "acos"; break;
            case SYN_EINGEBAUT_ATAN:   funktion = "atan"; break;
            case SYN_EINGEBAUT_ATAN2:  funktion = "atan2"; break;
            case SYN_EINGEBAUT_POTENZ: funktion = "pow"; break;
            case SYN_EINGEBAUT_EXP:    funktion = "exp"; break;
            case SYN_EINGEBAUT_LOG:    funktion = "log"; break;
            case SYN_EINGEBAUT_LOG2:   funktion = "log2"; break;
            case SYN_EINGEBAUT_LOG10:  funktion = "log10"; break;
            case SYN_EINGEBAUT_BODEN:  funktion = "floor"; break;
            case SYN_EINGEBAUT_DECKE:  funktion = "ceil"; break;
            case SYN_EINGEBAUT_ABS:    funktion = "abs"; break;
            case SYN_EINGEBAUT_MISCHE: funktion = "lerp"; break;
            case SYN_EINGEBAUT_RUNDE:  funktion = "sss_runde"; break;
            default: break;
        }
        if (funktion == NULL || p_anz < 1 || p_anz > 3)
        {
            return hlsl_fehler(h, k, "'%.*s' gibt es im Shader nicht.", (int)name.größe, name.daten);
        }
        const char* args = p_anz == 1 ? werte[0]
                         : p_anz == 2 ? hlsl_format(h, "%s, %s", werte[0], werte[1])
                         : hlsl_format(h, "%s, %s, %s", werte[0], werte[1], werte[2]);
        // Der Ergebnistyp eingebauter Mathematik ist der des ersten Arguments
        return hlsl_temp(h, typen[0], hlsl_format(h, "%s(%s)", funktion, args), k);
    }

    const HLSL_funktion_t* f = hlsl_funktion(h, ziel, k);
    if (f == NULL)
    {
        return "0";
    }
    HLSL_puffer_t ruf = {0};
    hlsl_schreibe(h, &ruf, "%s(", f->name);
    for (g32 i = 0; i < p_anz; ++i)
    {
        hlsl_schreibe(h, &ruf, "%s%s", i > 0 ? ", " : "", werte[i]);
    }
    hlsl_schreibe(h, &ruf, ")");
    if (ohne_wert)
    {
        hlsl_zeile(h, "%s;", ruf.daten);
        return "";
    }
    return hlsl_temp(h, rdt, ruf.daten, k);
}

// Die eingebaute Bündelmethode, die `k` ruft, sonst SYN_EINGEBAUT_KEINE
static SYN_eingebaut_e
hlsl_bündel_methode(const SYN_knoten_t* k)
{
    const SEM_symbol_t* r = k->ausdruck->aufruf.aufgelöste_routine;
    if (r == NULL || r->knoten == NULL || r->knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        return SYN_EINGEBAUT_KEINE;
    }
    const SYN_knoten_t* rumpf = r->knoten->deklaration->routine.ausdruck;
    SYN_eingebaut_e art = rumpf != NULL && rumpf->ausdruck != NULL ? rumpf->ausdruck->routine.eingebaut : SYN_EINGEBAUT_KEINE;
    return art >= SYN_EINGEBAUT_BÜNDEL_ALLE ? art : SYN_EINGEBAUT_KEINE;
}

// `Lade` und `Speichere`: Sichten gibt es im Shader nicht, also steht dort ein Feld fester Länge
static const char*
hlsl_bündel_speicher(HLSL_t* h, SYN_knoten_t* k, SYN_knoten_t* feld, SYN_knoten_t* ab, const char* bündel, const char* typ)
{
    SEM_datentyp_t* dt = sem_datentyp_voll(feld->datentyp);
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_FELD || dt->feld.anzahl <= 0)
    {
        return hlsl_fehler(h, k, "»Lade« und »Speichere« brauchen im Shader ein Feld fester Länge, etwa '[16]D32'.");
    }
    if (bündel != NULL && hlsl_ist_uniform(h, feld))
    {
        return hlsl_fehler(h, k, "Uniforms ('ego') sind im Shader unveränderlich.");
    }
    const char* ort = hlsl_ort(h, feld);
    if (ort == NULL)
    {
        ort = hlsl_temp(h, dt, hlsl_ausdruck(h, feld, NULL), feld);
    }
    // Eine feste Stelle bleibt ein Literal: So sieht `fxc` ohne Abrollen, welche Elemente gemeint sind
    g64 fest = 0;
    w32 ist_fest = ab == NULL || (ab->art == AST_KNOTEN_AUSDRUCK_GANZZAHL && ab->ausdruck->ganzzahl.hoch == 0);
    const char* stelle = "";
    if (!ist_fest)
    {
        stelle = hlsl_temp(h, ab->datentyp, hlsl_ausdruck(h, ab, NULL), ab);
    }
    else if (ab != NULL)
    {
        fest = (g64)ab->ausdruck->ganzzahl.wert;
        if (fest < 0 || fest > dt->feld.anzahl - 4)
        {
            return hlsl_fehler(h, k, "Die vier Bahnen liegen nicht alle im Feld.");
        }
    }
    const char* bahnen[4];
    for (g32 i = 0; i < 4; ++i)
    {
        bahnen[i] = ist_fest ? hlsl_format(h, "%s[%lld]", ort, (long long)(fest + i)) : hlsl_format(h, "%s[%s + %d]", ort, stelle, i);
        if (bündel != NULL)
        {
            hlsl_zeile(h, "%s = %s.%c;", bahnen[i], bündel, "xyzw"[i]);
        }
    }
    return bündel != NULL ? ""
        : hlsl_temp(h, k->datentyp, hlsl_format(h, "%s(%s, %s, %s, %s)", typ, bahnen[0], bahnen[1], bahnen[2], bahnen[3]), k);
}

// Eine eingebaute Methode von `Bündel` oder `Maske`. Empfänger und Argumente stehen danach in Variablen, das Ergebnis auch.
static const char*
hlsl_bündel_aufruf(HLSL_t* h, SYN_knoten_t* k, SYN_eingebaut_e art)
{
    BIS_feld_t argumente = k->ausdruck->aufruf.argumente;
    SYN_knoten_t* teile[3] = {NULL, NULL, NULL}; // Empfänger, dann die Argumente
    g32 n = 0;
    if (k->ausdruck->aufruf.ist_methoden_aufruf && k->ausdruck->aufruf.empfänger != NULL)
    {
        teile[n++] = k->ausdruck->aufruf.empfänger;
    }
    for (g32 i = 0; i < bis_feld_anzahl(argumente) && n < 3; ++i)
    {
        teile[n++] = bis_feld_zgr_element(argumente, i);
    }
    SEM_datentyp_t* dt = sem_datentyp_voll(k->datentyp);
    // Nur `Speichere` liefert nichts
    const char* typ = art == SYN_EINGEBAUT_BÜNDEL_SPEICHERE ? "" : hlsl_typ(h, dt, k);
    if (n == 0 || h->fehler)
    {
        return hlsl_fehler(h, k, "Dieser Aufruf lässt sich nicht übersetzen.");
    }
    if (art == SYN_EINGEBAUT_BÜNDEL_ALLE)
    {
        SEM_datentyp_t* bahn = dt->bündel.basis;
        return hlsl_temp(h, dt, hlsl_format(h, "(%s)(%s)", typ, hlsl_temp(h, bahn, hlsl_ausdruck(h, teile[0], bahn), k)), k);
    }
    if (art == SYN_EINGEBAUT_BÜNDEL_LADE)
    {
        return hlsl_bündel_speicher(h, k, teile[0], teile[1], NULL, typ);
    }

    // `Ordne` hat statt eines zweiten Werts ein festes Muster, `Speichere` ein Ziel
    g32 werte = art == SYN_EINGEBAUT_BÜNDEL_ORDNE || art == SYN_EINGEBAUT_BÜNDEL_SPEICHERE ? 1 : n;
    const char* w[3] = {"", "", ""};
    for (g32 i = 0; i < werte; ++i)
    {
        w[i] = hlsl_temp(h, sem_datentyp_voll(teile[i]->datentyp), hlsl_ausdruck(h, teile[i], NULL), teile[i]);
    }
    const char* a = w[0];
    const char* b = w[1];
    SEM_datentyp_t* quelle = sem_datentyp_voll(teile[0]->datentyp);
    const char* erg = NULL;
    switch (art)
    {
        case SYN_EINGEBAUT_BÜNDEL_SPEICHERE:
            return hlsl_bündel_speicher(h, k, teile[1], teile[2], a, "");
        case SYN_EINGEBAUT_BÜNDEL_MIN:        erg = hlsl_format(h, "min(%s, %s)", a, b); break;
        case SYN_EINGEBAUT_BÜNDEL_MAX:        erg = hlsl_format(h, "max(%s, %s)", a, b); break;
        case SYN_EINGEBAUT_BÜNDEL_BETRAG:     erg = hlsl_format(h, "abs(%s)", a); break;
        case SYN_EINGEBAUT_BÜNDEL_UND:        erg = hlsl_format(h, "%s & %s", a, b); break;
        case SYN_EINGEBAUT_BÜNDEL_ODER:       erg = hlsl_format(h, "%s | %s", a, b); break;
        case SYN_EINGEBAUT_BÜNDEL_XODER:      erg = hlsl_format(h, "%s ^ %s", a, b); break;
        case SYN_EINGEBAUT_BÜNDEL_NICHT:      erg = hlsl_format(h, "~%s", a); break;
        case SYN_EINGEBAUT_BÜNDEL_SUMME:      erg = hlsl_format(h, "(%s.x + %s.z) + (%s.y + %s.w)", a, a, a, a); break;
        case SYN_EINGEBAUT_BÜNDEL_KLEINSTE:   erg = hlsl_format(h, "min(min(%s.x, %s.z), min(%s.y, %s.w))", a, a, a, a); break;
        case SYN_EINGEBAUT_BÜNDEL_GRÖẞTE:     erg = hlsl_format(h, "max(max(%s.x, %s.z), max(%s.y, %s.w))", a, a, a, a); break;
        case SYN_EINGEBAUT_BÜNDEL_WÄHLE:      erg = hlsl_format(h, "%s ? %s : %s", a, b, w[2]); break;
        case SYN_EINGEBAUT_BÜNDEL_JEDE_WAHR:  erg = hlsl_format(h, "all(%s)", a); break;
        case SYN_EINGEBAUT_BÜNDEL_EINE_WAHR:  erg = hlsl_format(h, "any(%s)", a); break;
        case SYN_EINGEBAUT_BÜNDEL_ANZAHL:     erg = hlsl_format(h, "dot((uint4)%s, uint4(1u, 1u, 1u, 1u))", a); break;
        case SYN_EINGEBAUT_BÜNDEL_BITS:       erg = hlsl_format(h, "dot((uint4)%s, uint4(1u, 2u, 4u, 8u))", a); break;
        case SYN_EINGEBAUT_BÜNDEL_ERSTE:
            erg = hlsl_format(h, "%s.x ? 0u : %s.y ? 1u : %s.z ? 2u : %s.w ? 3u : 4u", a, a, a, a);
            break;
        case SYN_EINGEBAUT_BÜNDEL_ORDNE:
        {
            const n8* m = k->ausdruck->aufruf.bündel_muster;
            erg = m == NULL ? NULL
                : hlsl_format(h, "%s.%c%c%c%c", a, "xyzw"[m[0] & 3], "xyzw"[m[1] & 3], "xyzw"[m[2] & 3], "xyzw"[m[3] & 3]);
        } break;
        case SYN_EINGEBAUT_BÜNDEL_VERZAHNE_UNTEN:
            erg = hlsl_format(h, "%s(%s.x, %s.x, %s.y, %s.y)", typ, a, b, a, b);
            break;
        case SYN_EINGEBAUT_BÜNDEL_VERZAHNE_OBEN:
            erg = hlsl_format(h, "%s(%s.z, %s.z, %s.w, %s.w)", typ, a, b, a, b);
            break;
        case SYN_EINGEBAUT_BÜNDEL_VON:
            erg = hlsl_format(h, "(%s)%s", typ, a);
            break;
        case SYN_EINGEBAUT_BÜNDEL_UMGEDEUTET:
        {
            const char* von = quelle != NULL && quelle->bündel.ist_maske
                ? hlsl_format(h, "(%s ? uint4(~0u, ~0u, ~0u, ~0u) : uint4(0u, 0u, 0u, 0u))", a) : a;
            erg = hlsl_format(h, "%s(%s)", strcmp(typ, "float4") == 0 ? "asfloat" : strcmp(typ, "int4") == 0 ? "asint" : "asuint", von);
        } break;
        default: break;
    }
    if (erg == NULL)
    {
        const SYN_deklaration_t* dekl = k->ausdruck->aufruf.aufgelöste_routine->knoten->deklaration;
        BIS_text_t name = SynAusdr_Text((SYN_knoten_t*)bis_feld_zgr_element(dekl->namen, 0)).wert;
        if (art == SYN_EINGEBAUT_PROZESSOR_KANN)
        {
            return hlsl_fehler(h, k, "'Prozessor/Kann' fragt nach dem Prozessor; ein Shader läuft auf der Grafikkarte.");
        }
        return hlsl_fehler(h, k, "'%.*s' gibt es für Bündel im Shader nicht.", (int)name.größe, name.daten);
    }
    return hlsl_temp(h, dt, erg, k);
}

static const char*
hlsl_aufruf(HLSL_t* h, SYN_knoten_t* k)
{
    SYN_knoten_t* basis = k->ausdruck->aufruf.basis;
    BIS_feld_t argumente = k->ausdruck->aufruf.argumente;
    g32 anzahl = bis_feld_anzahl(argumente);
    SEM_datentyp_t* dt = sem_datentyp_voll(k->datentyp);

    if (k->ausdruck->aufruf.typ_abfrage != 0 && k->ausdruck->aufruf.info_datentyp != NULL)
    {
        SEM_datentyp_t* t = k->ausdruck->aufruf.info_datentyp;
        return hlsl_ganzzahl(h, k->ausdruck->aufruf.typ_abfrage == 1 ? t->größe : t->ausrichtung, dt, k);
    }
    if (k->ausdruck->aufruf.ist_dyn_aufruf)
    {
        return hlsl_fehler(h, k, "'*dyn' gibt es im Shader nicht.");
    }
    // `/Etwas(x)` und `Option/Etwas(x)`
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ && anzahl == 1)
    {
        return hlsl_variante_wert(h, k, dt, basis->ausdruck->variante_kurz.name, bis_feld_zgr_element(argumente, 0));
    }
    // Umwandlung `D32(x)`
    if (!k->ausdruck->aufruf.ist_methoden_aufruf && k->ausdruck->aufruf.aufgelöste_routine == NULL && basis != NULL &&
        basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP && anzahl == 1 && dt != NULL &&
        (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL || dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
         dt->art == SPF_DATENTYP_ART_BOOL))
    {
        SYN_knoten_t* a = bis_feld_zgr_element(argumente, 0);
        const char* typ = hlsl_typ(h, dt, k);
        return hlsl_format(h, "((%s)(%s))", typ, hlsl_ausdruck(h, a, NULL));
    }

    SYN_eingebaut_e bündel_methode = hlsl_bündel_methode(k);
    if (bündel_methode != SYN_EINGEBAUT_KEINE)
    {
        return hlsl_bündel_aufruf(h, k, bündel_methode);
    }

    const SPF_hlsl_routine_t* ziel = hlsl_ziel(h, k);
    if (ziel == NULL)
    {
        return hlsl_fehler(h, k, "Diesen Aufruf gibt es im Shader nicht (nur eigene Routinen, Methoden und std/mathe).");
    }
    SYN_knoten_t** liste = h->sp->Anfordern(h->sp, (g64)(anzahl > 0 ? anzahl : 1) * (g64)sizeof(SYN_knoten_t*));
    for (g32 i = 0; i < anzahl; ++i)
    {
        liste[i] = bis_feld_zgr_element(argumente, i);
    }
    return hlsl_rufe(h, ziel, k->ausdruck->aufruf.ist_methoden_aufruf ? k->ausdruck->aufruf.empfänger : NULL,
        liste, anzahl, k);
}

static const char*
hlsl_binär(HLSL_t* h, SYN_knoten_t* k)
{
    SYN_knoten_t* links = k->ausdruck->binär.links;
    SYN_knoten_t* rechts = k->ausdruck->binär.rechts;
    g32 op = k->ausdruck->binär.op;

    if (k->ausdruck->binär.operator_methode != NULL)
    {
        const SPF_hlsl_routine_t* ziel = hlsl_ziel(h, k);
        if (ziel == NULL)
        {
            return hlsl_fehler(h, k, "Dieser Operator lässt sich nicht übersetzen.");
        }
        const char* erg = hlsl_rufe(h, ziel, links, &rechts, 1, k);
        if (k->ausdruck->binär.operator_negieren)
        {
            return hlsl_format(h, "(!%s)", erg);
        }
        if (k->ausdruck->binär.operator_vergleich_op != 0)
        {
            return hlsl_format(h, "(%s %s 0)", erg, hlsl_operator(k->ausdruck->binär.operator_vergleich_op, false));
        }
        return erg;
    }

    SEM_datentyp_t* bündel = sem_datentyp_voll(links->datentyp);
    if (bündel == NULL || bündel->art != SPF_DATENTYP_ART_BÜNDEL)
    {
        bündel = sem_datentyp_voll(rechts->datentyp);
    }
    if (bündel != NULL && bündel->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        (void)hlsl_typ(h, bündel, k);
        // Beide Seiten einer Maske gelten immer; eine Zahl neben dem Bündel gilt für jede Bahn
        const char* l = hlsl_ausdruck(h, links, bündel->bündel.basis);
        const char* r = hlsl_ausdruck(h, rechts, bündel->bündel.basis);
        const char* zeichen = op == AST_AUSDRUCK_BINÄR_LUND ? "&&" : op == AST_AUSDRUCK_BINÄR_LODER ? "||" : hlsl_operator(op, false);
        return hlsl_format(h, "(%s %s %s)", l, zeichen, r);
    }

    if (op == AST_AUSDRUCK_BINÄR_LUND || op == AST_AUSDRUCK_BINÄR_LODER)
    {
        const char* l = hlsl_ausdruck(h, links, NULL);
        // Braucht die rechte Seite eigene Zeilen, läuft sie nur, wenn SSS sie auch auswertete
        HLSL_puffer_t* vorher = h->aus;
        HLSL_puffer_t rechte = {0};
        h->aus = &rechte;
        h->einzug += 1;
        const char* r = hlsl_ausdruck(h, rechts, NULL);
        h->einzug -= 1;
        h->aus = vorher;
        if (rechte.länge == 0)
        {
            return hlsl_format(h, "(%s %s %s)", l, op == AST_AUSDRUCK_BINÄR_LUND ? "&&" : "||", r);
        }
        const char* t = hlsl_format(h, "t%d", h->nummer++);
        hlsl_zeile(h, "bool %s = %s;", t, l);
        hlsl_zeile(h, "if (%s%s)", op == AST_AUSDRUCK_BINÄR_LUND ? "" : "!", t);
        hlsl_zeile(h, "{");
        hlsl_anhängen(h, h->aus, rechte.daten, rechte.länge);
        h->einzug += 1;
        hlsl_zeile(h, "%s = %s;", t, r);
        h->einzug -= 1;
        hlsl_zeile(h, "}");
        return t;
    }

    SEM_datentyp_t* ldt = hlsl_ausdruck_typ(links, NULL);
    SEM_datentyp_t* rdt = hlsl_ausdruck_typ(rechts, NULL);
    if (rdt != NULL && (rdt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
        (ldt != NULL && (ldt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)))
    {
        if (ldt == NULL || ldt->art != SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
            (ldt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
        {
            ldt = rdt;
        }
    }
    if (ldt != NULL && ldt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return hlsl_fehler(h, k, "Mit Zeigern rechnet ein Shader nicht.");
    }
    if (k->ausdruck->binär.marke_vergleichen)
    {
        SYN_knoten_t* wert = k->ausdruck->binär.marke_links_fest ? rechts : links;
        return hlsl_format(h, "(%s.hat %s %lld)", hlsl_ausdruck(h, wert, NULL),
            op == AST_AUSDRUCK_BINÄR_UNGLEICH ? "!=" : "==", (long long)k->ausdruck->binär.marke_wert);
    }
    w32 gleit = ldt != NULL && ldt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL;
    const char* l = hlsl_ausdruck(h, links, ldt);
    const char* r = hlsl_ausdruck(h, rechts, ldt);
    if (op == AST_AUSDRUCK_BINÄR_MODULO && gleit)
    {
        return hlsl_format(h, "fmod(%s, %s)", l, r);
    }
    const char* zeichen = hlsl_operator(op, gleit);
    if (zeichen == NULL || zeichen[0] == '?')
    {
        return hlsl_fehler(h, k, "Diesen Operator gibt es im Shader nicht.");
    }
    return hlsl_format(h, "(%s %s %s)", l, zeichen, r);
}

static const char*
hlsl_ausdruck(HLSL_t* h, SYN_knoten_t* k, SEM_datentyp_t* erwartet)
{
    if (k == NULL || h->fehler)
    {
        return "0";
    }
    SEM_datentyp_t* dt = hlsl_ausdruck_typ(k, erwartet);
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            return hlsl_ganzzahl(h, k->ausdruck->ganzzahl.hoch != 0 ? INT64_MAX : (g64)k->ausdruck->ganzzahl.wert, dt, k);
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
            return hlsl_gleitzahl(h, k->ausdruck->dezimalzahl.wert);
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return hlsl_ausdruck(h, k->ausdruck->klammer.ausdruck, erwartet);
        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        {
            if (k->datentyp != NULL && k->datentyp->art == SPF_DATENTYP_ART_EINHEIT)
            {
                return ""; // läuft nur beim Erstellen, womöglich erst nach dieser Übersetzung
            }
            const char* c = hlsl_konstante(h, k, dt);
            return c != NULL ? c : hlsl_ausdruck(h, k->ausdruck->ausführen.ausdruck, erwartet);
        }
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            if (k->symbol != NULL && k->symbol == h->auftrag->symbol_wahr)
            {
                return "true";
            }
            if (k->symbol != NULL && k->symbol == h->auftrag->symbol_unwahr)
            {
                return "false";
            }
            BIS_text_t name = SynAusdr_Text(k).wert;
            HLSL_lokal_t* l = hlsl_lokal_suchen(h, k->symbol, name);
            if (l != NULL)
            {
                return l->hlsl;
            }
            if (k->symbol != NULL && k->symbol->hat_konst_wert)
            {
                return hlsl_ganzzahl(h, k->symbol->konst_ganz_wert, dt, k);
            }
            const char* c = hlsl_konstante(h, k, dt);
            if (c != NULL)
            {
                return c;
            }
            if (k->symbol != NULL && k->symbol->art == SYM_KONSTANTE)
            {
                if (dt != NULL && hlsl_variante_art(dt) >= 0 && sem_datentyp_variante_suchen(dt, name) >= 0)
                {
                    return hlsl_variante_wert(h, k, dt, name, NULL);
                }
                SYN_knoten_t* d = k->symbol->knoten;
                if (d != NULL && d->art == AST_KNOTEN_DEKLARATION_KONSTANTE && d->deklaration->initialisierung != NULL)
                {
                    return hlsl_ausdruck(h, d->deklaration->initialisierung, dt);
                }
            }
            return hlsl_fehler(h, k, "'%.*s': globale Variablen gibt es im Shader nicht.", (int)name.größe, name.daten);
        }
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            const char* c = hlsl_konstante(h, k, dt);
            if (c != NULL)
            {
                return c;
            }
            if (k->symbol != NULL && k->symbol->hat_konst_wert)
            {
                return hlsl_ganzzahl(h, k->symbol->konst_ganz_wert, dt, k);
            }
            if (k->symbol != NULL && k->symbol->konst_ausdruck != NULL)
            {
                return hlsl_ausdruck(h, k->symbol->konst_ausdruck, dt);
            }
            const char* ort = hlsl_ort(h, k);
            if (ort != NULL)
            {
                return ort;
            }
            SYN_knoten_t* b = k->ausdruck->eigenschaft.basis;
            if (b != NULL && b->datentyp != NULL && k->ausdruck->eigenschaft.eigenschaft != NULL)
            {
                SEM_datentyp_t* bdt = sem_datentyp_voll(b->datentyp);
                BIS_text_t name = SynAusdr_Text(k->ausdruck->eigenschaft.eigenschaft).wert;
                if (b->symbol != NULL && b->symbol->art == SYM_DATENTYP)
                {
                    if (dt != NULL && hlsl_variante_art(dt) >= 0 && sem_datentyp_variante_suchen(dt, name) >= 0)
                    {
                        return hlsl_variante_wert(h, k, dt, name, NULL);
                    }
                }
                else if (bdt != NULL && bdt->art == SPF_DATENTYP_ART_SCHABLONE)
                {
                    // Feld eines berechneten Werts
                    const char* wert = hlsl_temp(h, bdt, hlsl_ausdruck(h, b, NULL), b);
                    return hlsl_format(h, "%s.%s", wert,
                        hlsl_vektor(bdt) > 0 ? hlsl_name(h, "", name) : hlsl_name(h, "f_", name));
                }
            }
            return hlsl_fehler(h, k, "Diesen Zugriff gibt es im Shader nicht.");
        }
        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            if (k->ausdruck->index.index_methode != NULL)
            {
                return hlsl_fehler(h, k, "Eigene Index-Methoden gibt es im Shader nicht.");
            }
            const char* ort = hlsl_ort(h, k);
            if (ort != NULL)
            {
                return ort;
            }
            SYN_knoten_t* b = k->ausdruck->index.basis;
            const char* wert = hlsl_temp(h, b->datentyp, hlsl_ausdruck(h, b, NULL), b);
            return hlsl_format(h, "%s[%s]", wert, hlsl_ausdruck(h, k->ausdruck->index.index, NULL));
        }
        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            SYN_knoten_t* innen = k->ausdruck->unär.ausdruck;
            switch (k->ausdruck->unär.op)
            {
                case AST_AUSDRUCK_UNÄR_MINUS:
                    return hlsl_format(h, "(-%s)", hlsl_ausdruck(h, innen, dt));
                case AST_AUSDRUCK_UNÄR_NEGIERUNG:
                    return hlsl_format(h, "(!%s)", hlsl_ausdruck(h, innen, dt));
                case AST_AUSDRUCK_UNÄR_INVERTIERUNG:
                    return hlsl_format(h, "(~%s)", hlsl_ausdruck(h, innen, dt));
                case AST_AUSDRUCK_UNÄR_DEREF:
                    return hlsl_ausdruck(h, innen, NULL);
                default:
                    return hlsl_fehler(h, k, "Zeiger gibt es im Shader nur als Argument.");
            }
        }
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            return hlsl_binär(h, k);
        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            return hlsl_kompositum(h, k, dt);
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
            return k->ausdruck->aufruf.rechenschritt != NULL
                ? hlsl_binär(h, k->ausdruck->aufruf.rechenschritt)
                : hlsl_aufruf(h, k);
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
            return hlsl_variante_wert(h, k, dt, k->ausdruck->variante_kurz.name, NULL);
        case AST_KNOTEN_AUSDRUCK_TEXT:
            return hlsl_fehler(h, k, "'Text' gibt es im Shader nicht.");
        default:
            return hlsl_fehler(h, k, "Diesen Ausdruck gibt es im Shader nicht.");
    }
}

// --- Anweisungen -----------------------------------------------------------------------------------------

// Ein Zweig in Klammern; seine Namen gelten nur darin
static void
hlsl_block(HLSL_t* h, SYN_knoten_t* k)
{
    hlsl_zeile(h, "{");
    h->einzug += 1;
    n64 vorher = bis_sf_anzahl(&h->lokale);
    if (k != NULL)
    {
        hlsl_anweisung(h, k);
    }
    h->lokale.basis.anzahl = vorher;
    h->einzug -= 1;
    hlsl_zeile(h, "}");
}

static void
hlsl_variable(HLSL_t* h, SYN_knoten_t* dekl)
{
    SYN_deklaration_t* d = dekl->deklaration;
    for (g32 i = 0; i < bis_feld_anzahl(d->namen); ++i)
    {
        SYN_knoten_t* nk = bis_feld_zgr_element(d->namen, i);
        SEM_symbol_t* symbol = nk->symbol != NULL ? nk->symbol : d->symbol;
        SEM_datentyp_t* dt = symbol != NULL && symbol->datentyp != NULL ? symbol->datentyp
                           : nk->datentyp != NULL ? nk->datentyp : dekl->datentyp;
        SYN_knoten_t* init = d->initialisierung;
        w32 hat_wert = init != NULL && syn_ausdruck_gültig(init) && init->art != AST_KNOTEN_AUSDRUCK_UNDEFINIERT;
        const char* wert = hat_wert ? hlsl_ausdruck(h, init, dt) : NULL;
        const char* name = hlsl_lokal(h, symbol, SynAusdr_Text(nk).wert);
        if (wert != NULL)
        {
            hlsl_zeile(h, "%s = %s;", hlsl_deklaration(h, sem_datentyp_voll(dt), name, dekl), wert);
        }
        else
        {
            hlsl_neu(h, sem_datentyp_voll(dt), name, dekl);
        }
    }
}

static void
hlsl_für(HLSL_t* h, SYN_knoten_t* k)
{
    SYN_anweisung_t* a = k->anweisung;
    SYN_knoten_t* quelle = hlsl_ohne_klammern(a->für.bedingung);
    if (quelle == NULL || a->für.iter_nächstes_sym != NULL)
    {
        hlsl_fehler(h, k, "'für' läuft im Shader nur über Bereiche und Felder fester Länge.");
        return;
    }
    SEM_symbol_t* sym = a->für.laufsymbol;
    BIS_text_t laufname = sym != NULL ? sym->name : bis_text("es");
    hlsl_zeile(h, "{");
    h->einzug += 1;
    n64 vorher = bis_sf_anzahl(&h->lokale);
    if (quelle->art == AST_KNOTEN_AUSDRUCK_REIHE)
    {
        SEM_datentyp_t* dt = sem_datentyp_voll(sym != NULL && sym->datentyp != NULL ? sym->datentyp : quelle->datentyp);
        const char* typ = dt != NULL && dt->art == SPF_DATENTYP_ART_GANZE_ZAHL ? hlsl_typ(h, dt, k) : "int";
        const char* von = hlsl_ausdruck(h, quelle->ausdruck->reihe.min, dt);
        const char* bis = hlsl_ausdruck(h, quelle->ausdruck->reihe.max, dt);
        const char* ende = hlsl_format(h, "t%d", h->nummer++);
        const char* zähler = hlsl_format(h, "t%d", h->nummer++);
        hlsl_zeile(h, "%s %s = %s;", typ, ende, bis);
        hlsl_zeile(h, "for (%s %s = %s; %s %s %s; ++%s)", typ, zähler, von, zähler,
            quelle->ausdruck->reihe.inklusiv ? "<=" : "<", ende, zähler);
        hlsl_zeile(h, "{");
        h->einzug += 1;
        hlsl_zeile(h, "%s %s = %s;", typ, hlsl_lokal(h, sym, laufname), zähler);
    }
    else
    {
        SEM_datentyp_t* dt = sem_datentyp_voll(quelle->datentyp);
        if (dt == NULL || dt->art != SPF_DATENTYP_ART_FELD || dt->feld.anzahl <= 0)
        {
            hlsl_fehler(h, k, "'für' läuft im Shader nur über Bereiche und Felder fester Länge.");
            h->einzug -= 1;
            hlsl_zeile(h, "}");
            return;
        }
        const char* feld = hlsl_ort(h, quelle);
        if (feld == NULL)
        {
            feld = hlsl_temp(h, dt, hlsl_ausdruck(h, quelle, NULL), quelle);
        }
        const char* zähler = hlsl_format(h, "t%d", h->nummer++);
        hlsl_zeile(h, "for (int %s = 0; %s < %lld; ++%s)", zähler, zähler, (long long)dt->feld.anzahl, zähler);
        hlsl_zeile(h, "{");
        h->einzug += 1;
        const char* element = hlsl_lokal(h, sym, laufname);
        hlsl_zeile(h, "%s = %s[%s];", hlsl_deklaration(h, sem_datentyp_voll(dt->feld.basis), element, k), feld, zähler);
    }
    hlsl_anweisung(h, a->für.rumpf);
    h->einzug -= 1;
    hlsl_zeile(h, "}");
    h->lokale.basis.anzahl = vorher;
    h->einzug -= 1;
    hlsl_zeile(h, "}");
}

// Bedingung, unter der `muster` auf `wert` passt; Bindungen entstehen in `bindungen`
static const char*
hlsl_muster(HLSL_t* h, SYN_muster_knoten_t* m, const char* wert, SEM_datentyp_t* dt, SYN_knoten_t* k,
    SYN_muster_knoten_t** bindung, const char** bindung_wert, SEM_datentyp_t** bindung_dt)
{
    switch (m->art)
    {
        case SYN_MUSTER_SONST:
        case SYN_MUSTER_PLATZHALTER:
            return "true";
        case SYN_MUSTER_LITERAL:
            return hlsl_format(h, "%s == %s", wert, hlsl_ausdruck(h, m->literal.ausdruck, dt));
        case SYN_MUSTER_BEREICH:
        {
            const char* von = hlsl_ausdruck(h, m->bereich.min, dt);
            const char* bis = hlsl_ausdruck(h, m->bereich.max, dt);
            return hlsl_format(h, "%s >= %s && %s %s %s", wert, von, wert, m->bereich.inklusiv ? "<=" : "<", bis);
        }
        case SYN_MUSTER_BINDUNG:
            *bindung = m;
            *bindung_wert = wert;
            *bindung_dt = dt;
            return "true";
        case SYN_MUSTER_ODER:
        {
            const char* erg = "false";
            for (g32 i = 0; i < bis_feld_anzahl(m->oder.alternativen); ++i)
            {
                SYN_muster_knoten_t* alt = bis_feld_zgr_element(m->oder.alternativen, i);
                erg = hlsl_format(h, "%s || (%s)", erg,
                    hlsl_muster(h, alt, wert, dt, k, bindung, bindung_wert, bindung_dt));
            }
            return erg;
        }
        case SYN_MUSTER_VARIANTE:
        {
            g32 art = hlsl_variante_art(dt);
            g32 index = art >= 0 ? sem_datentyp_variante_suchen(dt, m->variante.variante_name) : -1;
            if (index < 0)
            {
                break;
            }
            SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, index);
            if (art == 0)
            {
                return hlsl_format(h, "%s == %lld", wert, (long long)e->tag);
            }
            if (bis_feld_anzahl(m->variante.positionale) == 1)
            {
                SYN_muster_knoten_t* innen = bis_feld_zgr_element(m->variante.positionale, 0);
                if (innen->art == SYN_MUSTER_BINDUNG)
                {
                    *bindung = innen;
                    *bindung_wert = hlsl_format(h, "%s.wert", wert);
                    *bindung_dt = e->einzel_typ;
                }
                else if (innen->art != SYN_MUSTER_PLATZHALTER)
                {
                    break;
                }
            }
            return hlsl_format(h, "%s.hat == %lld", wert, (long long)e->tag);
        }
        default:
            break;
    }
    hlsl_fehler(h, k, "Dieses Muster gibt es im Shader nicht.");
    return "false";
}

static void
hlsl_weiche(HLSL_t* h, SYN_knoten_t* k)
{
    SYN_anweisung_t* a = k->anweisung;
    SEM_datentyp_t* dt = sem_datentyp_voll(a->weiche.ausdruck->datentyp);
    hlsl_zeile(h, "{");
    h->einzug += 1;
    const char* wert = hlsl_temp(h, dt, hlsl_ausdruck(h, a->weiche.ausdruck, NULL), a->weiche.ausdruck);
    const char* erledigt = hlsl_format(h, "t%d", h->nummer++);
    hlsl_zeile(h, "bool %s = false;", erledigt);
    for (g32 i = 0; i < bis_feld_anzahl(a->weiche.muster) && !h->fehler; ++i)
    {
        SYN_muster_t* zweig = bis_feld_zgr_element(a->weiche.muster, i);
        if (zweig->wächter != NULL)
        {
            hlsl_fehler(h, k, "Wächter in 'weiche' gibt es im Shader nicht.");
            break;
        }
        SYN_muster_knoten_t* bindung = NULL;
        const char* bindung_wert = NULL;
        SEM_datentyp_t* bindung_dt = NULL;
        const char* bedingung = hlsl_muster(h, zweig->muster, wert, dt, k, &bindung, &bindung_wert, &bindung_dt);
        // Keine `else if`-Kette: `raus` und `weiter` bleiben so an der Schleife darum
        hlsl_zeile(h, "if (!%s && (%s))", erledigt, bedingung);
        hlsl_zeile(h, "{");
        h->einzug += 1;
        n64 vorher = bis_sf_anzahl(&h->lokale);
        hlsl_zeile(h, "%s = true;", erledigt);
        if (bindung != NULL)
        {
            const char* name = hlsl_lokal(h, bindung->symbol, bindung->bindung.name);
            hlsl_zeile(h, "%s = %s;", hlsl_deklaration(h, sem_datentyp_voll(bindung_dt), name, k), bindung_wert);
        }
        hlsl_anweisung(h, zweig->anweisung);
        h->lokale.basis.anzahl = vorher;
        h->einzug -= 1;
        hlsl_zeile(h, "}");
    }
    h->einzug -= 1;
    hlsl_zeile(h, "}");
}

static void
hlsl_anweisung(HLSL_t* h, SYN_knoten_t* k)
{
    if (k == NULL || h->fehler)
    {
        return;
    }
    if (k->art == AST_KNOTEN_DEKLARATION_VARIABLE)
    {
        hlsl_variable(h, k);
        return;
    }
    if (k->kategorie != AST_KNOTEN_KATEGORIE_ANWEISUNG)
    {
        if (k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
        {
            (void)hlsl_ausdruck(h, k, NULL);
        }
        return;
    }
    SYN_anweisung_t* a = k->anweisung;
    switch (k->art)
    {
        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            n64 vorher = bis_sf_anzahl(&h->lokale);
            for (g32 i = 0; i < bis_feld_anzahl(a->block.anweisungen); ++i)
            {
                hlsl_anweisung(h, bis_feld_zgr_element(a->block.anweisungen, i));
            }
            h->lokale.basis.anzahl = vorher;
        } break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            SYN_knoten_t* d = a->deklaration.deklaration;
            if (d != NULL && d->art == AST_KNOTEN_DEKLARATION_VARIABLE)
            {
                hlsl_variable(h, d);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            SYN_knoten_t* links = a->zuweisung.links;
            if (hlsl_ist_uniform(h, links))
            {
                hlsl_fehler(h, k, "Uniforms ('ego') sind im Shader unveränderlich.");
                break;
            }
            SEM_datentyp_t* dt = sem_datentyp_voll(links->datentyp);
            g32 op = a->zuweisung.op != NULL ? a->zuweisung.op->art : SPF_GLIED_ZUWEISUNG;
            // `v += 1`: die Zahl gilt für jede Bahn
            w32 bündel_rechnen = op != SPF_GLIED_ZUWEISUNG && dt != NULL && dt->art == SPF_DATENTYP_ART_BÜNDEL;
            const char* wert = hlsl_ausdruck(h, a->zuweisung.rechts, bündel_rechnen ? dt->bündel.basis : dt);
            const char* ziel = hlsl_ort(h, links);
            if (ziel == NULL)
            {
                hlsl_fehler(h, k, "Dieses Ziel lässt sich im Shader nicht beschreiben.");
                break;
            }
            const char* zeichen = op == SPF_GLIED_ZUWEISUNG ? "=" : op == SPF_GLIED_ZUWEISUNG_PLUS ? "+=" :
                op == SPF_GLIED_ZUWEISUNG_MINUS ? "-=" : op == SPF_GLIED_ZUWEISUNG_STERN ? "*=" :
                op == SPF_GLIED_ZUWEISUNG_DOPPELPUNKT || op == SPF_GLIED_ZUWEISUNG_PISA ? "/=" :
                op == SPF_GLIED_ZUWEISUNG_PROZENT ? "%=" : NULL;
            if (zeichen == NULL || (op != SPF_GLIED_ZUWEISUNG && dt != NULL && !bündel_rechnen &&
                                    dt->art != SPF_DATENTYP_ART_GANZE_ZAHL && dt->art != SPF_DATENTYP_ART_DEZIMAL_ZAHL))
            {
                hlsl_fehler(h, k, "Diese Zuweisung gibt es im Shader nicht; schreibe den Ausdruck aus.");
                break;
            }
            SYN_knoten_t* z = hlsl_ohne_klammern(links);
            if (z->art == AST_KNOTEN_AUSDRUCK_INDEX && hlsl_bündel(sem_datentyp_voll(z->ausdruck->index.basis->datentyp)) != NULL &&
                z->ausdruck->index.index->art != AST_KNOTEN_AUSDRUCK_GANZZAHL)
            {
                // In eine Bahn, die erst zur Laufzeit feststeht, schreibt `fxc` nicht: das ganze Bündel neu setzen
                const char* v = hlsl_ort(h, z->ausdruck->index.basis);
                const char* bahn = hlsl_temp(h, z->ausdruck->index.index->datentyp,
                    hlsl_ausdruck(h, z->ausdruck->index.index, NULL), k);
                const char* neu = hlsl_temp(h, dt, op == SPF_GLIED_ZUWEISUNG ? wert
                    : op == SPF_GLIED_ZUWEISUNG_PROZENT && dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL
                        ? hlsl_format(h, "fmod(%s[%s], %s)", v, bahn, wert)
                        : hlsl_format(h, "%s[%s] %.1s %s", v, bahn, zeichen, wert), k);
                hlsl_zeile(h, "%s = uint4(0u, 1u, 2u, 3u) == (uint)%s ? (%s4)%s : %s;", v, bahn, hlsl_typ(h, dt, k), neu, v);
                break;
            }
            if (op == SPF_GLIED_ZUWEISUNG_PROZENT && dt != NULL && dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
            {
                hlsl_zeile(h, "%s = fmod(%s, %s);", ziel, ziel, wert);
                break;
            }
            hlsl_zeile(h, "%s %s %s;", ziel, zeichen, wert);
        } break;

        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
        {
            if (bis_feld_anzahl(a->mehrfach_bindung.ziele) != 1)
            {
                hlsl_fehler(h, k, "Mehrere Rückgabewerte gibt es im Shader nicht.");
                break;
            }
            SYN_bindung_ziel_t* z = bis_feld_zgr_element(a->mehrfach_bindung.ziele, 0);
            SEM_datentyp_t* dt = sem_datentyp_voll(z->datentyp != NULL ? z->datentyp : a->mehrfach_bindung.ausdruck->datentyp);
            const char* wert = hlsl_ausdruck(h, a->mehrfach_bindung.ausdruck, dt);
            if (z->ist_platzhalter)
            {
                break;
            }
            HLSL_lokal_t* l = z->ist_deklaration ? NULL : hlsl_lokal_suchen(h, z->symbol, z->name);
            if (l != NULL)
            {
                hlsl_zeile(h, "%s = %s;", l->hlsl, wert);
            }
            else
            {
                const char* name = hlsl_lokal(h, z->symbol, z->name);
                hlsl_zeile(h, "%s = %s;", hlsl_deklaration(h, dt, name, k), wert);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
            (void)hlsl_ausdruck(h, a->ausdruck.ausdruck, NULL);
            break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            if (a->wenn.muster != NULL)
            {
                hlsl_fehler(h, k, "Muster in 'wenn' gibt es im Shader nicht; verwende 'weiche'.");
                break;
            }
            hlsl_zeile(h, "if (%s)", hlsl_ausdruck(h, a->wenn.bedingung, NULL));
            hlsl_block(h, a->wenn.rumpf);
            if (a->wenn.alternative != NULL && a->wenn.alternative->art != AST_KNOTEN_ANWEISUNG_UNGÜLTIG)
            {
                hlsl_zeile(h, "else");
                hlsl_block(h, a->wenn.alternative);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            if (a->solange.muster != NULL)
            {
                hlsl_fehler(h, k, "Muster in 'solange' gibt es im Shader nicht.");
                break;
            }
            // Die Bedingung steht im Rumpf: ihre Zeilen laufen vor jedem Durchgang, auch nach `weiter`
            // Ohne `[loop]`: `fxc` muss abrollen dürfen, wenn der Rumpf ein Feld über den Zähler beschreibt
            hlsl_zeile(h, "while (true)");
            hlsl_zeile(h, "{");
            h->einzug += 1;
            hlsl_zeile(h, "if (!(%s)) break;", hlsl_ausdruck(h, a->solange.bedingung, NULL));
            hlsl_block(h, a->solange.rumpf);
            h->einzug -= 1;
            hlsl_zeile(h, "}");
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
            hlsl_für(h, k);
            break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
            hlsl_weiche(h, k);
            break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            if (bis_feld_anzahl(a->res.einträge) > 1)
            {
                hlsl_fehler(h, k, "Mehrere Rückgabewerte gibt es im Shader nicht.");
                break;
            }
            if (a->res.ausdruck != NULL && syn_ausdruck_gültig(a->res.ausdruck))
            {
                const char* wert = hlsl_ausdruck(h, a->res.ausdruck, h->rückgabe);
                hlsl_zeile(h, "return %s;", wert);
            }
            else
            {
                hlsl_zeile(h, "return;");
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
            hlsl_zeile(h, "break;");
            break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
            hlsl_zeile(h, "continue;");
            break;

        // Auf der Grafikkarte gibt es keine Laufzeitprüfungen
        case AST_KNOTEN_ANWEISUNG_ANNAHME:
        case AST_KNOTEN_ANWEISUNG_UNERREICHBAR:
            break;

        default:
            hlsl_fehler(h, k, "Diese Anweisung gibt es im Shader nicht.");
            break;
    }
}

// --- Routinen --------------------------------------------------------------------------------------------

static const HLSL_funktion_t*
hlsl_funktion(HLSL_t* h, const SPF_hlsl_routine_t* routine, const SYN_knoten_t* ort)
{
    for (n64 i = 0; i < bis_sf_anzahl(&h->funktions_namen); ++i)
    {
        HLSL_funktion_t* f = bis_sf_element(&h->funktions_namen, i);
        if (f->id == routine->id)
        {
            if (!f->fertig)
            {
                hlsl_fehler(h, ort, "Rekursion gibt es im Shader nicht.");
                return NULL;
            }
            return f;
        }
    }
    SYN_deklaration_t* dekl = routine->dekl->deklaration;
    SYN_knoten_t* r = dekl->routine.ausdruck;
    SYN_knoten_t* namensknoten = bis_feld_zgr_element(dekl->namen, 0);
    BIS_text_t name = SynAusdr_Text(namensknoten).wert;
    HLSL_funktion_t neu = {.id = routine->id, .name = hlsl_name(h, hlsl_format(h, "f%d_", h->nummer++), name)};
    bis_sf_hinzufügen(h->sp, &h->funktions_namen, neu);
    HLSL_funktion_t* f = bis_sf_element(&h->funktions_namen, bis_sf_anzahl(&h->funktions_namen) - 1);

    // Stand des Aufrufers merken
    HLSL_puffer_t* aus = h->aus;
    g32 einzug = h->einzug;
    g32 aufrufer = h->routine;
    SEM_datentyp_t* rückgabe = h->rückgabe;
    n64 lokale = bis_sf_anzahl(&h->lokale);

    HLSL_puffer_t rumpf = {0};
    h->aus = &rumpf;
    h->einzug = 1;
    h->routine = routine->id;
    h->rückgabe = routine->datentyp != NULL ? sem_datentyp_voll(routine->datentyp->routine.rückgabe) : NULL;

    HLSL_puffer_t kopf = {0};
    BIS_feld_t parameter = r->ausdruck->routine.parameter;
    for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
    {
        SYN_knoten_t* pk = bis_feld_zgr_element(parameter, i);
        SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
        SEM_symbol_t* s = pk->symbol != NULL ? pk->symbol : pn->symbol;
        SEM_datentyp_t* pdt = sem_datentyp_voll(s != NULL && s->datentyp != NULL ? s->datentyp : pk->datentyp);
        const char* art = "";
        w32 shader_ego = false;
        if (pdt != NULL && pdt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            pdt = sem_datentyp_voll(pdt->zeiger.basis);
            art = "inout ";
            shader_ego = pdt != NULL && pdt->deklaration == h->auftrag->shader->deklaration &&
                bis_text_ist_gleich(pdt->monomorph_name, h->auftrag->shader->monomorph_name) && i == 0 &&
                r->ausdruck->routine.ist_methode;
        }
        const char* pname = hlsl_lokal(h, s, SynAusdr_Text(pn).wert);
        ((HLSL_lokal_t*)bis_sf_element(&h->lokale, bis_sf_anzahl(&h->lokale) - 1))->ist_shader_ego = shader_ego;
        hlsl_schreibe(h, &kopf, "%s%s%s", i > 0 ? ", " : "", art, hlsl_deklaration(h, pdt, pname, pk));
    }
    const char* rtyp = h->rückgabe == NULL ? "void" : hlsl_typ(h, h->rückgabe, routine->dekl);

    for (g32 i = 0; i < bis_feld_anzahl(r->ausdruck->routine.eingeprägt); ++i)
    {
        hlsl_variable(h, bis_feld_zgr_element(r->ausdruck->routine.eingeprägt, i));
    }
    SYN_knoten_t* körper = r->ausdruck->routine.rumpf;
    hlsl_anweisung(h, körper);
    // `fxc` sieht nicht, dass jeder Weg schon zurückgekehrt ist
    if (h->rückgabe != NULL && h->rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
    {
        hlsl_zeile(h, "return (%s)0;", rtyp);
    }
    hlsl_schreibe(h, &h->funktionen, "%s %s(%s)\n{\n%s}\n\n", rtyp, f->name,
        kopf.länge > 0 ? kopf.daten : "", rumpf.länge > 0 ? rumpf.daten : "");

    h->aus = aus;
    h->einzug = einzug;
    h->routine = aufrufer;
    h->rückgabe = rückgabe;
    h->lokale.basis.anzahl = lokale;
    f->fertig = true;
    return f;
}

// --- Uniforms und Einstiege ------------------------------------------------------------------------------

static const char*
hlsl_wort(HLSL_t* h, g64 versatz)
{
    return hlsl_format(h, "sss_u[%lld].%c", (long long)(versatz / 16), "xyzw"[(versatz % 16) / 4]);
}

// Zuweisungen, die den Wert an `ort` aus den Rohworten ab `versatz` lesen (SSS-Layout, nicht das von HLSL)
static void
hlsl_uniform_laden(HLSL_t* h, HLSL_puffer_t* p, SEM_datentyp_t* dt, const char* ort, g64 versatz)
{
    dt = sem_datentyp_voll(dt);
    if (dt == NULL)
    {
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && dt->größe == 4)
    {
        hlsl_schreibe(h, p, "    %s = asfloat(%s);\n", ort, hlsl_wort(h, versatz));
    }
    else if (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL && (dt->größe == 4 || dt->größe == 8))
    {
        // Von 64 Bit zählt die untere Hälfte
        hlsl_schreibe(h, p, "    %s = %s(%s);\n", ort, sem_datentyp_ist_vorzeichenlos(dt) ? "asuint" : "asint",
            hlsl_wort(h, versatz));
    }
    else if (dt->art == SPF_DATENTYP_ART_BOOL)
    {
        hlsl_schreibe(h, p, "    %s = %s != 0u;\n", ort, hlsl_wort(h, versatz));
    }
    else if (dt->art == SPF_DATENTYP_ART_VARIANTE && hlsl_variante_art(dt) == 0)
    {
        g64 größe = dt->größe < 4 ? dt->größe : 4;
        hlsl_schreibe(h, p, "    %s = asint((%s >> %lld) & %s);\n", ort, hlsl_wort(h, versatz),
            (long long)((versatz % 4) * 8), größe == 1 ? "0xFFu" : größe == 2 ? "0xFFFFu" : "0xFFFFFFFFu");
    }
    else if (dt->art == SPF_DATENTYP_ART_SCHABLONE)
    {
        g32 vektor = hlsl_vektor(dt);
        for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
            const char* feld = hlsl_format(h, "%s.%s", ort,
                vektor > 0 ? hlsl_name(h, "", e->name) : hlsl_name(h, "f_", e->name));
            hlsl_uniform_laden(h, p, e->datentyp, feld, versatz + e->versatz);
        }
    }
    else if (hlsl_bündel(dt) != NULL)
    {
        for (g32 i = 0; i < 4; ++i)
        {
            const char* wort = hlsl_wort(h, versatz + i * 4);
            const char* bahn = dt->bündel.ist_maske ? hlsl_format(h, "%s != 0u", wort)
                : hlsl_format(h, "%s(%s)", dt->bündel.basis->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ? "asfloat"
                    : sem_datentyp_ist_vorzeichenlos(dt->bündel.basis) ? "asuint" : "asint", wort);
            hlsl_schreibe(h, p, "    %s.%c = %s;\n", ort, "xyzw"[i], bahn);
        }
    }
    else if (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl > 0)
    {
        g64 schritt = dt->größe / dt->feld.anzahl;
        for (g64 i = 0; i < dt->feld.anzahl; ++i)
        {
            hlsl_uniform_laden(h, p, dt->feld.basis, hlsl_format(h, "%s[%lld]", ort, (long long)i), versatz + i * schritt);
        }
    }
    else
    {
        hlsl_fehler(h, NULL, "Ein Feld des Shaders hat einen Typ, den es im Shader nicht gibt "
            "(erlaubt sind D32, G32, N32, G64, N64, Bool, Vek2/3/4, Mat4, D32x4, G32x4, N32x4, Schablonen und Felder daraus).");
    }
}

// Der Parametertyp hinter dem Zeiger, z. B. `Vertexeingabe` von `ein | *Vertexeingabe`
static SEM_datentyp_t*
hlsl_parameter_basis(const SPF_hlsl_routine_t* r, g32 i)
{
    if (r->datentyp == NULL || i >= bis_feld_anzahl(r->datentyp->routine.parameter))
    {
        return NULL;
    }
    SEM_datentyp_t* dt = *(SEM_datentyp_t**)bis_feld_zgr_element(r->datentyp->routine.parameter, i);
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = dt->zeiger.basis;
    }
    return sem_datentyp_voll(dt);
}

BIS_text_t
spf_hlsl_übersetzen(const SPF_hlsl_auftrag_t* auftrag)
{
    HLSL_t h = {.auftrag = auftrag, .sp = auftrag->speicher};
    bis_sf_init(&h.typ_namen);
    bis_sf_init(&h.funktions_namen);
    bis_sf_init(&h.lokale);
    BIS_text_t leer = bis_text("");

    const SPF_hlsl_routine_t* vertex = NULL;
    const SPF_hlsl_routine_t* fragment = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(auftrag->routinen); ++i)
    {
        const SPF_hlsl_routine_t* r = bis_sf_element(auftrag->routinen, i);
        if (r->id == auftrag->vertex) vertex = r;
        if (r->id == auftrag->fragment) fragment = r;
    }
    if (vertex == NULL || fragment == NULL)
    {
        hlsl_fehler(&h, NULL, "'Vertex' oder 'Fragment' fehlt.");
        return leer;
    }

    SEM_datentyp_t* shader = sem_datentyp_voll(auftrag->shader);
    const char* shader_typ = hlsl_typ(&h, shader, shader->deklaration);
    SEM_datentyp_t* sein = hlsl_parameter_basis(vertex, 1);
    SEM_datentyp_t* fein = hlsl_parameter_basis(fragment, 1);
    const char* sein_typ = hlsl_typ(&h, sein, vertex->dekl);
    const char* fein_typ = hlsl_typ(&h, fein, fragment->dekl);
    const HLSL_funktion_t* vs = hlsl_funktion(&h, vertex, vertex->dekl);
    const HLSL_funktion_t* ps = hlsl_funktion(&h, fragment, fragment->dekl);
    HLSL_puffer_t laden = {0};
    hlsl_uniform_laden(&h, &laden, shader, "e", 0);
    if (h.fehler || vs == NULL || ps == NULL)
    {
        return leer;
    }
    SEM_datentyp_t* saus = sem_datentyp_voll(vertex->datentyp->routine.rückgabe);
    const char* saus_typ = hlsl_typ(&h, saus, vertex->dekl);

    HLSL_puffer_t q = {0};
    g64 worte = (shader->größe + 15) / 16;
    hlsl_schreibe(&h, &q, "// Erzeugt von SSS aus '%.*s'\n", (int)shader->symbol->name.größe, shader->symbol->name.daten);
    hlsl_schreibe(&h, &q, "cbuffer sss_b0 : register(b0) { uint4 sss_u[%lld]; };\n", (long long)(worte > 0 ? worte : 1));
    hlsl_schreibe(&h, &q, "cbuffer sss_b1 : register(b1) { uint sss_basis; uint sss_uebergaben; };\n");
    hlsl_schreibe(&h, &q, "Texture2D sss_t[4] : register(t0);\nSamplerState sss_s[4] : register(s0);\n");
    // Die Wurzelsignatur im Shader selbst: das Backend braucht keine eigene Beschreibung
    hlsl_schreibe(&h, &q, "#define SSS_WURZEL \"RootFlags(ALLOW_INPUT_ASSEMBLER_INPUT_LAYOUT), CBV(b0), RootConstants(num32BitConstants=2, b1), \" \\\n"
        "    \"DescriptorTable(SRV(t0, numDescriptors=4), visibility=SHADER_VISIBILITY_PIXEL), \" \\\n"
        "    \"DescriptorTable(Sampler(s0, numDescriptors=4), visibility=SHADER_VISIBILITY_PIXEL)\"\n\n");
    // `Option[Vek4]` ist immer da: `Fragment` liefert sie
    hlsl_schreibe(&h, &q,
        "struct sss_option { uint hat; float4 wert; };\n"
        "sss_option sss_nichts() { sss_option o = (sss_option)0; return o; }\n"
        "sss_option sss_etwas(float4 w) { sss_option o; o.hat = 1u; o.wert = w; return o; }\n"
        "float sss_runde(float x) { return sign(x) * floor(abs(x) + 0.5); }\n"
        "float4 sss_runde(float4 x) { return sign(x) * floor(abs(x) + 0.5); }\n\n");
    hlsl_anhängen(&h, &q, h.typen.daten != NULL ? h.typen.daten : "", h.typen.länge);
    hlsl_schreibe(&h, &q, "\nstatic %s sss_ego;\n\n", shader_typ);
    hlsl_schreibe(&h, &q, "void sss_laden()\n{\n    %s e = (%s)0;\n%s    sss_ego = e;\n}\n\n",
        shader_typ, shader_typ, laden.länge > 0 ? laden.daten : "");
    hlsl_anhängen(&h, &q, h.funktionen.daten, h.funktionen.länge);

    hlsl_schreibe(&h, &q, "struct sss_uebergang\n{\n    float4 ort : SV_Position;\n");
    for (g32 i = 0; i < 8; ++i)
    {
        hlsl_schreibe(&h, &q, "    float4 w%d : W%d;\n", i, i);
    }
    hlsl_schreibe(&h, &q, "};\n\n[RootSignature(SSS_WURZEL)]\nsss_uebergang sss_vs(");
    for (g32 i = 0; i < 8; ++i)
    {
        hlsl_schreibe(&h, &q, "float4 a%d : A%d, ", i, i);
    }
    hlsl_schreibe(&h, &q, "uint nummer : SV_VertexID)\n{\n    sss_laden();\n");
    hlsl_schreibe(&h, &q, "    %s ein = (%s)0;\n    ein.f_nummer = nummer + sss_basis;\n", sein_typ, sein_typ);
    for (g32 i = 0; i < 8; ++i)
    {
        hlsl_schreibe(&h, &q, "    ein.f_werte[%d] = a%d;\n", i, i);
    }
    hlsl_schreibe(&h, &q, "    %s aus = %s(sss_ego, ein);\n    sss_uebergang u;\n    u.ort = aus.f_ort;\n",
        saus_typ, vs->name);
    for (g32 i = 0; i < 8; ++i)
    {
        hlsl_schreibe(&h, &q, "    u.w%d = aus.f_werte[%d];\n", i, i);
    }
    hlsl_schreibe(&h, &q, "    return u;\n}\n\n");

    hlsl_schreibe(&h, &q, "[RootSignature(SSS_WURZEL)]\nfloat4 sss_ps(sss_uebergang u) : SV_Target\n{\n    sss_laden();\n");
    hlsl_schreibe(&h, &q, "    %s ein = (%s)0;\n", fein_typ, fein_typ);
    // In D3D ist SV_Position.w das w des Clip-Raums; SSS erwartet 1 : w
    hlsl_schreibe(&h, &q, "    ein.f_ort = float4(u.ort.xyz, 1.0 / u.ort.w);\n");
    for (g32 i = 0; i < 8; ++i)
    {
        hlsl_schreibe(&h, &q, "    if (sss_uebergaben > %du) ein.f_werte[%d] = u.w%d;\n", i, i, i);
    }
    hlsl_schreibe(&h, &q,
        "    sss_option farbe = %s(sss_ego, ein);\n    if (farbe.hat == 0u) discard;\n    return farbe.wert;\n}\n",
        ps->name);
    if (h.fehler)
    {
        return leer;
    }
    return (BIS_text_t){.daten = q.daten, .größe = (g32)q.länge};
}
