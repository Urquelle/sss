// C-Header-Erzeugung für `--dekl <datei.h>` (k/ffi.md 5.6, sss-uaw.4.4)
#include "spf/c_dekl.h"

#include "bis/segment_feld.h"

#include <inttypes.h>
#include <stdio.h>
#include <string.h>

typedef struct SPF_c_dekl_puffer_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(char) zeichen;
} SPF_c_dekl_puffer_t;

typedef struct SPF_c_dekl_typ_eintrag_t
{
    SEM_datentyp_t* datentyp;
    BIS_text_t c_name;
    w32 ausgegeben;
    w32 im_besuch;
} SPF_c_dekl_typ_eintrag_t;

typedef struct SPF_c_dekl_export_t
{
    BIS_text_t c_name;
    SYN_knoten_t* routine_knoten;
    SEM_datentyp_t* routine_typ;
} SPF_c_dekl_export_t;

typedef struct SPF_c_dekl_bauer_t
{
    BIS_speicher_t* speicher;
    SPF_c_dekl_puffer_t aus;
    BIS_SegmentFeld(SPF_c_dekl_typ_eintrag_t) schablonen;
    BIS_SegmentFeld(SPF_c_dekl_typ_eintrag_t) varianten;
    BIS_SegmentFeld(BIS_text_t) vergebene_typnamen;
    BIS_SegmentFeld(SPF_c_dekl_export_t) exports;
} SPF_c_dekl_bauer_t;

static void
c_dekl_zeichen(SPF_c_dekl_puffer_t* p, char c)
{
    bis_sf_hinzufügen(p->speicher, &p->zeichen, c);
}

static void
c_dekl_cstr(SPF_c_dekl_puffer_t* p, const char* s)
{
    if (s == NULL) return;
    for (; *s != '\0'; ++s)
    {
        c_dekl_zeichen(p, *s);
    }
}

static void
c_dekl_text(SPF_c_dekl_puffer_t* p, BIS_text_t t)
{
    if (t.daten == NULL || t.größe <= 0) return;
    for (g32 i = 0; i < t.größe; ++i)
    {
        c_dekl_zeichen(p, t.daten[i]);
    }
}

static void
c_dekl_g64(SPF_c_dekl_puffer_t* p, g64 wert)
{
    char buf[32];
    snprintf(buf, sizeof(buf), "%" PRId64, (int64_t)wert);
    c_dekl_cstr(p, buf);
}

static BIS_text_t
c_dekl_puffer_abschließen(SPF_c_dekl_puffer_t* p)
{
    n64 gr = bis_sf_anzahl(&p->zeichen);
    char* flach = (char*)p->speicher->Anfordern(p->speicher, (g64)(gr + 1));
    for (n64 i = 0; i < gr; ++i)
    {
        flach[i] = bis_sf_wert(&p->zeichen, i);
    }
    flach[gr] = '\0';
    BIS_text_t erg = { .daten = flach, .größe = (g32)gr, .länge = 0 };
    return erg;
}

static w32
c_dekl_ist_c_schlüsselwort(const char* s)
{
    static const char* const wörter[] = {
        "alignas", "alignof", "auto", "bool", "break", "case", "char", "class",
        "const", "constexpr", "continue", "default", "delete", "do", "double",
        "else", "enum", "extern", "false", "float", "for", "goto", "if", "inline",
        "int", "long", "namespace", "new", "nullptr", "operator", "private",
        "protected", "public", "register", "restrict", "return", "short", "signed",
        "sizeof", "static", "struct", "switch", "template", "this", "thread_local",
        "true", "typedef", "typename", "union", "unsigned", "using", "virtual",
        "void", "volatile", "while"
    };
    for (size_t i = 0; i < sizeof(wörter) / sizeof(wörter[0]); ++i)
    {
        if (strcmp(s, wörter[i]) == 0)
        {
            return true;
        }
    }
    return false;
}

// Bereinigt einen SSS-Bezeichner zu einem gültigen ASCII-C-Bezeichner (Umlaute, Sonderzeichen, C-Schlüsselwörter).
static BIS_text_t
c_dekl_bezeichner_bereinigen(BIS_speicher_t* speicher, BIS_text_t name, const char* ersatz)
{
    SPF_c_dekl_puffer_t p = { .speicher = speicher };
    bis_sf_init(&p.zeichen);

    if (name.daten != NULL && name.größe > 0)
    {
        for (g32 i = 0; i < name.größe; )
        {
            n8 c = (n8)name.daten[i];
            if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
                (c >= '0' && c <= '9') || c == '_')
            {
                c_dekl_zeichen(&p, (char)c);
                i += 1;
            }
            else if (c == 0xC3 && i + 1 < name.größe)
            {
                n8 c2 = (n8)name.daten[i + 1];
                switch (c2)
                {
                    case 0xA4: c_dekl_cstr(&p, "ae"); break; // ä
                    case 0xB6: c_dekl_cstr(&p, "oe"); break; // ö
                    case 0xBC: c_dekl_cstr(&p, "ue"); break; // ü
                    case 0x84: c_dekl_cstr(&p, "Ae"); break; // Ä
                    case 0x96: c_dekl_cstr(&p, "Oe"); break; // Ö
                    case 0x9C: c_dekl_cstr(&p, "Ue"); break; // Ü
                    case 0x9F: c_dekl_cstr(&p, "ss"); break; // ß
                    default:   c_dekl_zeichen(&p, '_'); break;
                }
                i += 2;
            }
            else if (i + 2 < name.größe && memcmp(name.daten + i, "ẞ", 3) == 0)
            {
                c_dekl_cstr(&p, "SS");
                i += 3;
            }
            else
            {
                // Multi-Byte UTF-8 Sequenz oder ASCII-Sonderzeichen als '_'
                c_dekl_zeichen(&p, '_');
                if ((c & 0xE0) == 0xC0) i += 2;
                else if ((c & 0xF0) == 0xE0) i += 3;
                else if ((c & 0xF8) == 0xF0) i += 4;
                else i += 1;
            }
        }
    }

    if (bis_sf_anzahl(&p.zeichen) == 0)
    {
        c_dekl_cstr(&p, ersatz != NULL ? ersatz : "_wert");
    }

    BIS_text_t erg = c_dekl_puffer_abschließen(&p);
    if (erg.größe > 0 && erg.daten[0] >= '0' && erg.daten[0] <= '9')
    {
        SPF_c_dekl_puffer_t q = { .speicher = speicher };
        bis_sf_init(&q.zeichen);
        c_dekl_zeichen(&q, '_');
        c_dekl_text(&q, erg);
        erg = c_dekl_puffer_abschließen(&q);
    }
    if (c_dekl_ist_c_schlüsselwort(erg.daten))
    {
        SPF_c_dekl_puffer_t q = { .speicher = speicher };
        bis_sf_init(&q.zeichen);
        c_dekl_text(&q, erg);
        c_dekl_zeichen(&q, '_');
        erg = c_dekl_puffer_abschließen(&q);
    }
    return erg;
}

static BIS_text_t
c_dekl_include_guard(BIS_speicher_t* speicher, BIS_text_t header_pfad)
{
    const char* basis = header_pfad.daten;
    g32 basis_len = header_pfad.größe;
    if (basis != NULL && basis_len > 0)
    {
        for (g32 i = basis_len - 1; i >= 0; --i)
        {
            if (basis[i] == '/' || basis[i] == '\\' || basis[i] == ':')
            {
                basis = header_pfad.daten + i + 1;
                basis_len = header_pfad.größe - (i + 1);
                break;
            }
        }
    }

    SPF_c_dekl_puffer_t p = { .speicher = speicher };
    bis_sf_init(&p.zeichen);
    c_dekl_cstr(&p, "SSS_DEKL_");
    w32 hat_zeichen = false;
    if (basis != NULL && basis_len > 0)
    {
        for (g32 i = 0; i < basis_len; ++i)
        {
            char c = basis[i];
            if (c >= 'a' && c <= 'z')
            {
                c_dekl_zeichen(&p, (char)(c - 'a' + 'A'));
                hat_zeichen = true;
            }
            else if ((c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
            {
                c_dekl_zeichen(&p, c);
                hat_zeichen = true;
            }
            else
            {
                c_dekl_zeichen(&p, '_');
            }
        }
    }
    if (!hat_zeichen)
    {
        c_dekl_cstr(&p, "HEADER_H");
    }
    return c_dekl_puffer_abschließen(&p);
}

// Vergleicht zwei Schablonen- oder Variantentypen unabhängig von `konst`-Kopien
static w32
c_dekl_typ_identisch(SEM_datentyp_t* a, SEM_datentyp_t* b)
{
    if (a == b) return true;
    if (a == NULL || b == NULL || a->art != b->art) return false;

    if (a->art == SPF_DATENTYP_ART_SCHABLONE || a->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        if (a->ist_undurchsichtig && b->ist_undurchsichtig)
        {
            if (a->symbol != NULL && a->symbol == b->symbol) return true;
            if (a->deklaration != NULL && a->deklaration == b->deklaration) return true;
            return false;
        }
        if (a->schablone.eigenschaften.anfang != NULL &&
            a->schablone.eigenschaften.anfang == b->schablone.eigenschaften.anfang)
        {
            return true;
        }
        if (a->symbol != NULL && a->symbol == b->symbol &&
            bis_text_ist_gleich(a->monomorph_name, b->monomorph_name))
        {
            return true;
        }
        return false;
    }

    if (a->art == SPF_DATENTYP_ART_VARIANTE)
    {
        if (a->variante.einträge.anfang != NULL &&
            a->variante.einträge.anfang == b->variante.einträge.anfang)
        {
            return true;
        }
        if (a->symbol != NULL && a->symbol == b->symbol &&
            bis_text_ist_gleich(a->monomorph_name, b->monomorph_name))
        {
            return true;
        }
        return false;
    }

    return false;
}

static BIS_text_t
c_dekl_typname_roh(SEM_datentyp_t* dt)
{
    if (dt == NULL) return bis_text("");
    if (dt->monomorph_name.daten != NULL && dt->monomorph_name.größe > 0)
    {
        return dt->monomorph_name;
    }
    if (dt->symbol != NULL && dt->symbol->name.daten != NULL && dt->symbol->name.größe > 0)
    {
        return dt->symbol->name;
    }
    if (dt->deklaration != NULL && dt->deklaration->deklaration != NULL &&
        bis_feld_anzahl(dt->deklaration->deklaration->namen) > 0)
    {
        SYN_knoten_t* nk = bis_feld_zgr_element(dt->deklaration->deklaration->namen, 0);
        if (nk != NULL && nk->ausdruck != NULL)
        {
            return SynAusdr_Text(nk).wert;
        }
    }
    return bis_text("");
}

static w32
c_dekl_typname_vergeben(SPF_c_dekl_bauer_t* b, BIS_text_t name)
{
    n64 anz = bis_sf_anzahl(&b->vergebene_typnamen);
    for (n64 i = 0; i < anz; ++i)
    {
        if (bis_text_ist_gleich(bis_sf_wert(&b->vergebene_typnamen, i), name))
        {
            return true;
        }
    }
    return false;
}

static BIS_text_t
c_dekl_typname_eindeutig(SPF_c_dekl_bauer_t* b, SEM_datentyp_t* dt, const char* ersatz)
{
    BIS_text_t basis = c_dekl_bezeichner_bereinigen(b->speicher, c_dekl_typname_roh(dt), ersatz);
    if (!c_dekl_typname_vergeben(b, basis))
    {
        bis_sf_hinzufügen(b->speicher, &b->vergebene_typnamen, basis);
        return basis;
    }
    for (g32 nr = 2; ; ++nr)
    {
        SPF_c_dekl_puffer_t p = { .speicher = b->speicher };
        bis_sf_init(&p.zeichen);
        c_dekl_text(&p, basis);
        c_dekl_zeichen(&p, '_');
        c_dekl_g64(&p, nr);
        BIS_text_t kandidat = c_dekl_puffer_abschließen(&p);
        if (!c_dekl_typname_vergeben(b, kandidat))
        {
            bis_sf_hinzufügen(b->speicher, &b->vergebene_typnamen, kandidat);
            return kandidat;
        }
    }
}

static SPF_c_dekl_typ_eintrag_t*
c_dekl_schablone_suchen(SPF_c_dekl_bauer_t* b, SEM_datentyp_t* dt)
{
    n64 anz = bis_sf_anzahl(&b->schablonen);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_c_dekl_typ_eintrag_t* e = bis_sf_element(&b->schablonen, i);
        if (c_dekl_typ_identisch(e->datentyp, dt))
        {
            return e;
        }
    }
    return NULL;
}

static SPF_c_dekl_typ_eintrag_t*
c_dekl_variante_suchen(SPF_c_dekl_bauer_t* b, SEM_datentyp_t* dt)
{
    n64 anz = bis_sf_anzahl(&b->varianten);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_c_dekl_typ_eintrag_t* e = bis_sf_element(&b->varianten, i);
        if (c_dekl_typ_identisch(e->datentyp, dt))
        {
            return e;
        }
    }
    return NULL;
}

static void
c_dekl_typ_einsammeln(SPF_c_dekl_bauer_t* b, SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt)) return;

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_ZEIGER:
            c_dekl_typ_einsammeln(b, dt->zeiger.basis);
            break;

        case SPF_DATENTYP_ART_FELD:
            c_dekl_typ_einsammeln(b, dt->feld.basis);
            break;

        case SPF_DATENTYP_ART_ROUTINE:
            if (dt->routine.ist_c)
            {
                for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
                {
                    c_dekl_typ_einsammeln(b, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i));
                }
                c_dekl_typ_einsammeln(b, dt->routine.rückgabe);
            }
            break;

        case SPF_DATENTYP_ART_VARIANTE:
            if (dt->variante.ist_nische)
            {
                c_dekl_typ_einsammeln(b, dt->variante.nische_typ);
            }
            else if (!dt->variante.hat_payload && c_dekl_variante_suchen(b, dt) == NULL)
            {
                SEM_datentyp_t* kanon = (dt->symbol != NULL && dt->symbol->datentyp != NULL) ? dt->symbol->datentyp : dt;
                SPF_c_dekl_typ_eintrag_t neu = {
                    .datentyp = kanon,
                    .c_name = c_dekl_typname_eindeutig(b, kanon, "SSS_Variante"),
                };
                bis_sf_hinzufügen(b->speicher, &b->varianten, neu);
            }
            break;

        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            if (c_dekl_schablone_suchen(b, dt) != NULL)
            {
                return;
            }
            SEM_datentyp_t* kanon = (dt->symbol != NULL && dt->symbol->datentyp != NULL &&
                c_dekl_typ_identisch(dt->symbol->datentyp, dt))
                ? dt->symbol->datentyp
                : dt;
            SPF_c_dekl_typ_eintrag_t neu = {
                .datentyp = kanon,
                .c_name = c_dekl_typname_eindeutig(b, kanon,
                    kanon->art == SPF_DATENTYP_ART_VEREINIGUNG ? "SSS_Vereinigung" : "SSS_Schablone"),
            };
            bis_sf_hinzufügen(b->speicher, &b->schablonen, neu);

            if (!kanon->ist_undurchsichtig)
            {
                g32 felder = bis_feld_anzahl(kanon->schablone.eigenschaften);
                for (g32 i = 0; i < felder; ++i)
                {
                    SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(kanon->schablone.eigenschaften, i);
                    c_dekl_typ_einsammeln(b, e->datentyp);
                }
            }
            break;
        }

        default:
            break;
    }
}

static const char*
c_dekl_skalar_typname(SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt)) return "void";
    if (dt->art == SPF_DATENTYP_ART_EINHEIT) return "void";
    if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
    {
        return dt->größe <= 4 ? "float" : "double";
    }
    if (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL)
    {
        w32 u = sem_datentyp_ist_vorzeichenlos(dt);
        switch (dt->größe)
        {
            case 1: return u ? "uint8_t"  : "int8_t";
            case 2: return u ? "uint16_t" : "int16_t";
            case 4: return u ? "uint32_t" : "int32_t";
            default: return u ? "uint64_t" : "int64_t";
        }
    }
    return "void";
}

// Formatiert einen C-Deklarator rekursiv von innen nach außen (Mehrfachzeiger und Felder [N]T).
static BIS_text_t
c_dekl_deklarator_bauen(SPF_c_dekl_bauer_t* b, SEM_datentyp_t* dt, BIS_text_t innen)
{
    if (!Datentyp_Gültig(dt))
    {
        SPF_c_dekl_puffer_t p = { .speicher = b->speicher };
        bis_sf_init(&p.zeichen);
        c_dekl_cstr(&p, "void");
        if (innen.größe > 0) { c_dekl_zeichen(&p, ' '); c_dekl_text(&p, innen); }
        return c_dekl_puffer_abschließen(&p);
    }

    // Option[*T] / Option[[*]T] ist in C genau der darunterliegende Zeiger
    if (dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.ist_nische)
    {
        return c_dekl_deklarator_bauen(b, dt->variante.nische_typ, innen);
    }

    // `fremd (…) -> R` ist in C ein Funktionszeiger: `R (*innen)(…)`
    if (dt->art == SPF_DATENTYP_ART_ROUTINE && dt->routine.ist_c)
    {
        SPF_c_dekl_puffer_t neu = { .speicher = b->speicher };
        bis_sf_init(&neu.zeichen);
        c_dekl_cstr(&neu, "(*");
        c_dekl_text(&neu, innen);
        c_dekl_cstr(&neu, ")(");
        g32 anzahl = bis_feld_anzahl(dt->routine.parameter);
        for (g32 i = 0; i < anzahl; ++i)
        {
            if (i > 0) c_dekl_cstr(&neu, ", ");
            SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
            c_dekl_text(&neu, c_dekl_deklarator_bauen(b, p, bis_text("")));
        }
        c_dekl_cstr(&neu, anzahl > 0 ? ")" : "void)");
        return c_dekl_deklarator_bauen(b, dt->routine.rückgabe, c_dekl_puffer_abschließen(&neu));
    }

    if (dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        SEM_datentyp_t* ziel = dt->zeiger.basis;
        w32 ziel_ist_feld = Datentyp_Gültig(ziel) &&
            (ziel->art == SPF_DATENTYP_ART_FELD || ziel->art == SPF_DATENTYP_ART_BÜNDEL);

        SPF_c_dekl_puffer_t neu = { .speicher = b->speicher };
        bis_sf_init(&neu.zeichen);
        if (ziel_ist_feld) c_dekl_zeichen(&neu, '(');
        c_dekl_zeichen(&neu, '*');
        if (innen.größe > 0 && innen.daten[0] != '*' && innen.daten[0] != '(' && innen.daten[0] != '[' && !ziel_ist_feld)
        {
            c_dekl_zeichen(&neu, ' ');
        }
        c_dekl_text(&neu, innen);
        if (ziel_ist_feld) c_dekl_zeichen(&neu, ')');
        return c_dekl_deklarator_bauen(b, ziel, c_dekl_puffer_abschließen(&neu));
    }

    if (dt->art == SPF_DATENTYP_ART_FELD || dt->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        w32 ist_bündel = dt->art == SPF_DATENTYP_ART_BÜNDEL;
        g64 anzahl = ist_bündel ? dt->bündel.anzahl : dt->feld.anzahl;
        SPF_c_dekl_puffer_t neu = { .speicher = b->speicher };
        bis_sf_init(&neu.zeichen);
        c_dekl_text(&neu, innen);
        c_dekl_zeichen(&neu, '[');
        c_dekl_g64(&neu, anzahl > 0 ? anzahl : 1);
        c_dekl_zeichen(&neu, ']');
        return c_dekl_deklarator_bauen(b, ist_bündel ? dt->bündel.basis : dt->feld.basis, c_dekl_puffer_abschließen(&neu));
    }

    SPF_c_dekl_puffer_t p = { .speicher = b->speicher };
    bis_sf_init(&p.zeichen);

    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        SPF_c_dekl_typ_eintrag_t* e = c_dekl_schablone_suchen(b, dt);
        c_dekl_text(&p, e != NULL ? e->c_name : bis_text("void"));
    }
    else if (dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        SPF_c_dekl_typ_eintrag_t* e = c_dekl_variante_suchen(b, dt);
        if (e != NULL)
        {
            c_dekl_text(&p, e->c_name);
        }
        else
        {
            c_dekl_cstr(&p, c_dekl_skalar_typname(dt->variante.tag_typ));
        }
    }
    else
    {
        c_dekl_cstr(&p, c_dekl_skalar_typname(dt));
    }

    if (innen.größe > 0)
    {
        if (innen.daten[0] != '*')
        {
            c_dekl_zeichen(&p, ' ');
        }
        c_dekl_text(&p, innen);
    }
    return c_dekl_puffer_abschließen(&p);
}

// Topologische Ausgabe der struct-Definitionen (nur Wert-Abhängigkeiten: eingebettete Schablonen und Felder)
static void c_dekl_schablone_ausgeben(SPF_c_dekl_bauer_t* b, SPF_c_dekl_typ_eintrag_t* eintrag);

// Ein Bündel ist in C ein Feld, liegt aber auf 16 Byte ausgerichtet
static w32
c_dekl_ist_bündelfeld(SEM_datentyp_t* dt)
{
    while (Datentyp_Gültig(dt) && dt->art == SPF_DATENTYP_ART_FELD)
    {
        dt = dt->feld.basis;
    }
    return Datentyp_Gültig(dt) && dt->art == SPF_DATENTYP_ART_BÜNDEL;
}

static void
c_dekl_wert_abhängigkeit_ausgeben(SPF_c_dekl_bauer_t* b, SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt)) return;
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        c_dekl_wert_abhängigkeit_ausgeben(b, dt->feld.basis);
        return;
    }
    if ((dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG) && !dt->ist_undurchsichtig)
    {
        SPF_c_dekl_typ_eintrag_t* dep = c_dekl_schablone_suchen(b, dt);
        if (dep != NULL)
        {
            c_dekl_schablone_ausgeben(b, dep);
        }
    }
}

static void
c_dekl_schablone_ausgeben(SPF_c_dekl_bauer_t* b, SPF_c_dekl_typ_eintrag_t* eintrag)
{
    if (eintrag == NULL || eintrag->ausgegeben || eintrag->im_besuch || eintrag->datentyp->ist_undurchsichtig)
    {
        return;
    }
    eintrag->im_besuch = true;

    SEM_datentyp_t* s = eintrag->datentyp;
    g32 felder = bis_feld_anzahl(s->schablone.eigenschaften);
    for (g32 i = 0; i < felder; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(s->schablone.eigenschaften, i);
        c_dekl_wert_abhängigkeit_ausgeben(b, e->datentyp);
    }

    c_dekl_cstr(&b->aus, s->art == SPF_DATENTYP_ART_VEREINIGUNG ? "union " : "struct ");
    c_dekl_text(&b->aus, eintrag->c_name);
    c_dekl_cstr(&b->aus, " {\n");
    if (felder == 0)
    {
        c_dekl_cstr(&b->aus, "    uint8_t _leer;\n");
    }
    for (g32 i = 0; i < felder; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(s->schablone.eigenschaften, i);
        BIS_text_t fname = c_dekl_bezeichner_bereinigen(b->speicher, e->name, "_feld");
        BIS_text_t dekl = c_dekl_deklarator_bauen(b, e->datentyp, fname);
        c_dekl_cstr(&b->aus, c_dekl_ist_bündelfeld(e->datentyp) ? "    SSS_BUENDEL " : "    ");
        c_dekl_text(&b->aus, dekl);
        c_dekl_cstr(&b->aus, ";\n");
    }
    c_dekl_cstr(&b->aus, "};\n\n");

    eintrag->im_besuch = false;
    eintrag->ausgegeben = true;
}

static w32
c_dekl_ist_option_zeiger(SEM_datentyp_t* dt)
{
    return Datentyp_Gültig(dt) && dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.ist_nische;
}

w32
spf_c_dekl_erzeugen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_text_t header_pfad,
    BIS_text_t* ausgabe,
    SPF_diagnostik_t* diagnostik)
{
    if (speicher == NULL || semantik == NULL || semantik->asb == NULL || ausgabe == NULL)
    {
        return false;
    }

    SPF_c_dekl_bauer_t b = {0};
    b.speicher = speicher;
    b.aus.speicher = speicher;
    bis_sf_init(&b.aus.zeichen);
    bis_sf_init(&b.schablonen);
    bis_sf_init(&b.varianten);
    bis_sf_init(&b.vergebene_typnamen);
    bis_sf_init(&b.exports);

    // 1. Alle #export-Routinen der obersten Ebene einsammeln
    g32 anw_anz = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anw_anz; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung == NULL || anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        Syn_Deklaration* knoten = anweisung->anweisung->deklaration.deklaration;
        if (knoten == NULL || knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE || knoten->deklaration == NULL)
        {
            continue;
        }
        SYN_deklaration_t* dekl = knoten->deklaration;
        SYN_knoten_t* routine = dekl->routine.ausdruck;
        if (routine == NULL || routine->ausdruck == NULL || !routine->ausdruck->routine.ist_export)
        {
            continue;
        }

        SEM_symbol_t* sym = dekl->symbol;
        SEM_datentyp_t* r_dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : knoten->datentyp;
        if (!Datentyp_Gültig(r_dt) || r_dt->art != SPF_DATENTYP_ART_ROUTINE)
        {
            continue;
        }

        SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->namen, 0);
        BIS_text_t sss_name = SynAusdr_Text(name_knoten).wert;
        BIS_text_t c_name = routine->ausdruck->routine.export_name.größe > 0
            ? routine->ausdruck->routine.export_name
            : sss_name;

        SPF_c_dekl_export_t exp = {
            .c_name = c_name,
            .routine_knoten = routine,
            .routine_typ = r_dt,
        };
        bis_sf_hinzufügen(speicher, &b.exports, exp);

        // Typen aus Parametern und Rückgabe einsammeln
        g32 p_anz = bis_feld_anzahl(r_dt->routine.parameter);
        for (g32 k = 0; k < p_anz; ++k)
        {
            SEM_datentyp_t* pt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, k);
            c_dekl_typ_einsammeln(&b, pt);
        }
        if (r_dt->routine.rückgabe != NULL)
        {
            c_dekl_typ_einsammeln(&b, r_dt->routine.rückgabe);
        }
    }

    n64 exp_anz = bis_sf_anzahl(&b.exports);
    if (exp_anz == 0)
    {
        if (diagnostik != NULL)
        {
            SPF_fehler_t* f = spf_fehler(
                speicher,
                bis_text("--dekl erfordert mindestens eine mit '#export' markierte Routine"),
                SPF_FEHLER_KENNUNG_FREMD_FEHLER);
            spf_diagnostik_melden_fehler(speicher, diagnostik, (SPF_spanne_t){0}, f);
        }
        return false;
    }

    // 2. Header-Kopf mit Include-Guard, <stdint.h> und extern "C"
    BIS_text_t guard = c_dekl_include_guard(speicher, header_pfad);
    c_dekl_cstr(&b.aus, "/* Automatisch von SSS (--dekl) erzeugt. Nicht von Hand bearbeiten. */\n");
    c_dekl_cstr(&b.aus, "#ifndef ");
    c_dekl_text(&b.aus, guard);
    c_dekl_cstr(&b.aus, "\n#define ");
    c_dekl_text(&b.aus, guard);
    c_dekl_cstr(&b.aus, "\n\n#include <stdint.h>\n\n#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n");
    w32 hat_bündel = false;
    for (n64 i = 0; i < bis_sf_anzahl(&b.schablonen); ++i)
    {
        SPF_c_dekl_typ_eintrag_t* se = bis_sf_element(&b.schablonen, i);
        for (g32 k = 0; k < bis_feld_anzahl(se->datentyp->schablone.eigenschaften); ++k)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(se->datentyp->schablone.eigenschaften, k);
            hat_bündel = hat_bündel || c_dekl_ist_bündelfeld(e->datentyp);
        }
    }
    if (hat_bündel)
    {
        c_dekl_cstr(&b.aus, "#ifndef SSS_BUENDEL\n#ifdef __cplusplus\n#define SSS_BUENDEL alignas(16)\n#else\n"
            "#define SSS_BUENDEL _Alignas(16)\n#endif\n#endif\n\n");
    }

    // 3. Varianten-Typdefinitionen und Konstanten
    n64 var_anz = bis_sf_anzahl(&b.varianten);
    for (n64 i = 0; i < var_anz; ++i)
    {
        SPF_c_dekl_typ_eintrag_t* ve = bis_sf_element(&b.varianten, i);
        SEM_datentyp_t* vt = ve->datentyp;
        const char* tag_c = c_dekl_skalar_typname(vt->variante.tag_typ);
        c_dekl_cstr(&b.aus, "typedef ");
        c_dekl_cstr(&b.aus, tag_c);
        c_dekl_zeichen(&b.aus, ' ');
        c_dekl_text(&b.aus, ve->c_name);
        c_dekl_cstr(&b.aus, ";\n");

        g32 e_anz = bis_feld_anzahl(vt->variante.einträge);
        for (g32 k = 0; k < e_anz; ++k)
        {
            SEM_datentyp_variante_eintrag_t* ein = bis_feld_zgr_element(vt->variante.einträge, k);
            BIS_text_t ename = c_dekl_bezeichner_bereinigen(speicher, ein->name, "Eintrag");
            c_dekl_cstr(&b.aus, "#define ");
            c_dekl_text(&b.aus, ve->c_name);
            c_dekl_zeichen(&b.aus, '_');
            c_dekl_text(&b.aus, ename);
            c_dekl_cstr(&b.aus, " ((");
            c_dekl_text(&b.aus, ve->c_name);
            c_dekl_cstr(&b.aus, ")");
            c_dekl_g64(&b.aus, ein->tag);
            c_dekl_cstr(&b.aus, ")\n");
        }
        c_dekl_zeichen(&b.aus, '\n');
    }

    // 4. Vorwärtsdeklarationen aller Schablonen (auch undurchsichtige fremd-Typen)
    n64 sch_anz = bis_sf_anzahl(&b.schablonen);
    if (sch_anz > 0)
    {
        for (n64 i = 0; i < sch_anz; ++i)
        {
            SPF_c_dekl_typ_eintrag_t* se = bis_sf_element(&b.schablonen, i);
            c_dekl_cstr(&b.aus, se->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ? "typedef union " : "typedef struct ");
            c_dekl_text(&b.aus, se->c_name);
            c_dekl_zeichen(&b.aus, ' ');
            c_dekl_text(&b.aus, se->c_name);
            c_dekl_cstr(&b.aus, ";\n");
        }
        c_dekl_zeichen(&b.aus, '\n');

        // 5. Konkrete struct-Definitionen in topologischer Reihenfolge
        for (n64 i = 0; i < sch_anz; ++i)
        {
            c_dekl_schablone_ausgeben(&b, bis_sf_element(&b.schablonen, i));
        }
    }

    // 6. Funktionsprototypen für alle Exports
    for (n64 i = 0; i < exp_anz; ++i)
    {
        SPF_c_dekl_export_t* exp = bis_sf_element(&b.exports, i);
        SEM_datentyp_t* r_dt = exp->routine_typ;
        BIS_feld_t ast_params = exp->routine_knoten->ausdruck->routine.parameter;
        g32 p_anz = bis_feld_anzahl(r_dt->routine.parameter);
        g32 ast_p_anz = bis_feld_anzahl(ast_params);

        // Parameterliste aufbauen
        SPF_c_dekl_puffer_t param_p = { .speicher = speicher };
        bis_sf_init(&param_p.zeichen);
        c_dekl_text(&param_p, exp->c_name);
        c_dekl_zeichen(&param_p, '(');
        if (p_anz == 0)
        {
            c_dekl_cstr(&param_p, "void");
        }
        else
        {
            for (g32 k = 0; k < p_anz; ++k)
            {
                if (k > 0) c_dekl_cstr(&param_p, ", ");
                SEM_datentyp_t* pt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, k);
                BIS_text_t pname = bis_text("");
                if (k < ast_p_anz)
                {
                    SYN_knoten_t* pk = bis_feld_zgr_element(ast_params, k);
                    if (pk != NULL && pk->deklaration != NULL && bis_feld_anzahl(pk->deklaration->namen) > 0)
                    {
                        SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
                        pname = c_dekl_bezeichner_bereinigen(speicher, SynAusdr_Text(pn).wert, "p");
                    }
                }
                if (pname.größe == 0)
                {
                    char ers[24];
                    snprintf(ers, sizeof(ers), "p%d", k);
                    pname = c_dekl_bezeichner_bereinigen(speicher, bis_text(ers), "p");
                }
                // Bei Top-Level-Parametern kein äußeres `const` auf Wertparametern (nur auf Zeigerzielen)
                BIS_text_t pdekl = c_dekl_deklarator_bauen(&b, pt, pname);
                c_dekl_text(&param_p, pdekl);
                if (c_dekl_ist_option_zeiger(pt))
                {
                    c_dekl_cstr(&param_p, " /* darf NULL sein */");
                }
            }
        }
        c_dekl_zeichen(&param_p, ')');

        BIS_text_t proto = c_dekl_deklarator_bauen(&b, r_dt->routine.rückgabe, c_dekl_puffer_abschließen(&param_p));
        c_dekl_text(&b.aus, proto);
        c_dekl_zeichen(&b.aus, ';');
        if (c_dekl_ist_option_zeiger(r_dt->routine.rückgabe))
        {
            c_dekl_cstr(&b.aus, " /* Ergebnis darf NULL sein */");
        }
        c_dekl_zeichen(&b.aus, '\n');
    }

    c_dekl_cstr(&b.aus, "\n#ifdef __cplusplus\n}\n#endif\n\n#endif /* ");
    c_dekl_text(&b.aus, guard);
    c_dekl_cstr(&b.aus, " */\n");

    *ausgabe = c_dekl_puffer_abschließen(&b.aus);
    return true;
}
