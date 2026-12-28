#include "bis/json.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct BIS_json_leser_t
{
    BIS_speicher_t* speicher;
    const char* daten;
    g64 größe;
    g64 pos;
    g32 tiefe;
    w32 fehler;
} BIS_json_leser_t;

static void
bis_json_leerzeichen_überspringen(BIS_json_leser_t* l)
{
    while (l->pos < l->größe)
    {
        char z = l->daten[l->pos];
        if (z == ' ' || z == '\t' || z == '\r' || z == '\n')
        {
            l->pos += 1;
        }
        else
        {
            break;
        }
    }
}

static g32
bis_json_hex_wert(char z)
{
    if (z >= '0' && z <= '9') return z - '0';
    if (z >= 'a' && z <= 'f') return 10 + (z - 'a');
    if (z >= 'A' && z <= 'F') return 10 + (z - 'A');
    return -1;
}

static w32
bis_json_hex4_lesen(BIS_json_leser_t* l, n32* erg)
{
    if (l->pos + 4 > l->größe)
    {
        return false;
    }

    n32 wert = 0;
    for (g32 i = 0; i < 4; ++i)
    {
        g32 d = bis_json_hex_wert(l->daten[l->pos + i]);
        if (d < 0)
        {
            return false;
        }
        wert = (wert << 4) | (n32)d;
    }
    l->pos += 4;
    *erg = wert;
    return true;
}

static g32
bis_json_utf8_kodieren(n32 cp, char ziel[4])
{
    if (cp <= 0x7F)
    {
        ziel[0] = (char)cp;
        return 1;
    }
    if (cp <= 0x7FF)
    {
        ziel[0] = (char)(0xC0 | ((cp >> 6) & 0x1F));
        ziel[1] = (char)(0x80 | (cp & 0x3F));
        return 2;
    }
    if (cp <= 0xFFFF)
    {
        ziel[0] = (char)(0xE0 | ((cp >> 12) & 0x0F));
        ziel[1] = (char)(0x80 | ((cp >> 6) & 0x3F));
        ziel[2] = (char)(0x80 | (cp & 0x3F));
        return 3;
    }
    if (cp <= 0x10FFFF)
    {
        ziel[0] = (char)(0xF0 | ((cp >> 18) & 0x07));
        ziel[1] = (char)(0x80 | ((cp >> 12) & 0x3F));
        ziel[2] = (char)(0x80 | ((cp >> 6) & 0x3F));
        ziel[3] = (char)(0x80 | (cp & 0x3F));
        return 4;
    }
    ziel[0] = '?';
    return 1;
}

static w32
bis_json_text_lesen(BIS_json_leser_t* l, BIS_text_t* erg)
{
    if (l->pos >= l->größe || l->daten[l->pos] != '"')
    {
        l->fehler = true;
        return false;
    }
    l->pos += 1;

    // Erste Passage: maximale Ausgabelänge berechnen (<= Roh-Byte-Länge + 4)
    g64 start = l->pos;
    g64 ende = start;
    while (ende < l->größe)
    {
        char z = l->daten[ende];
        if (z == '"')
        {
            break;
        }
        if (z == '\\')
        {
            ende += 2;
            continue;
        }
        if ((n8)z < 0x20)
        {
            l->fehler = true;
            return false;
        }
        ende += 1;
    }
    if (ende >= l->größe || l->daten[ende] != '"')
    {
        l->fehler = true;
        return false;
    }

    g64 max_len = (ende - start) + 4;
    char* puffer = (char*)l->speicher->Anfordern(l->speicher, max_len + 1);
    if (puffer == NULL)
    {
        l->fehler = true;
        return false;
    }

    g64 out = 0;
    while (l->pos < ende)
    {
        char z = l->daten[l->pos++];
        if (z != '\\')
        {
            puffer[out++] = z;
            continue;
        }

        if (l->pos >= ende)
        {
            l->fehler = true;
            return false;
        }

        char esc = l->daten[l->pos++];
        switch (esc)
        {
            case '"':  puffer[out++] = '"';  break;
            case '\\': puffer[out++] = '\\'; break;
            case '/':  puffer[out++] = '/';  break;
            case 'b':  puffer[out++] = '\b'; break;
            case 'f':  puffer[out++] = '\f'; break;
            case 'n':  puffer[out++] = '\n'; break;
            case 'r':  puffer[out++] = '\r'; break;
            case 't':  puffer[out++] = '\t'; break;
            case 'u':
            {
                n32 cp = 0;
                if (!bis_json_hex4_lesen(l, &cp))
                {
                    l->fehler = true;
                    return false;
                }
                // UTF-16 Surrogate-Paar kombinieren (z. B. Emojis)
                if (cp >= 0xD800 && cp <= 0xDBFF &&
                    l->pos + 6 <= ende &&
                    l->daten[l->pos] == '\\' && l->daten[l->pos + 1] == 'u')
                {
                    g64 gemerkt = l->pos;
                    l->pos += 2;
                    n32 tief = 0;
                    if (bis_json_hex4_lesen(l, &tief) && tief >= 0xDC00 && tief <= 0xDFFF)
                    {
                        cp = 0x10000 + (((cp - 0xD800) << 10) | (tief - 0xDC00));
                    }
                    else
                    {
                        l->pos = gemerkt;
                    }
                }
                char u8[4];
                g32 anz = bis_json_utf8_kodieren(cp, u8);
                for (g32 k = 0; k < anz; ++k)
                {
                    puffer[out++] = u8[k];
                }
                break;
            }
            default:
                l->fehler = true;
                return false;
        }
    }

    if (l->pos >= l->größe || l->daten[l->pos] != '"')
    {
        l->fehler = true;
        return false;
    }
    l->pos += 1;

    puffer[out] = '\0';
    erg->daten = puffer;
    erg->größe = out;
    erg->länge = bis_text_länge(*erg);
    return true;
}

static BIS_json_wert_t* bis_json_wert_lesen(BIS_json_leser_t* l);

static BIS_json_wert_t*
bis_json_wert_neu(BIS_speicher_t* speicher, BIS_json_art_e art)
{
    BIS_json_wert_t* w = (BIS_json_wert_t*)speicher->Anfordern(speicher, (g64)sizeof(BIS_json_wert_t));
    if (w != NULL)
    {
        memset(w, 0, sizeof(BIS_json_wert_t));
        w->art = art;
        bis_sf_init(&w->elemente);
        bis_sf_init(&w->paare);
    }
    return w;
}

static BIS_json_wert_t*
bis_json_zahl_lesen(BIS_json_leser_t* l)
{
    g64 start = l->pos;
    if (l->pos < l->größe && l->daten[l->pos] == '-')
    {
        l->pos += 1;
    }

    if (l->pos >= l->größe || l->daten[l->pos] < '0' || l->daten[l->pos] > '9')
    {
        l->fehler = true;
        return NULL;
    }

    if (l->daten[l->pos] == '0')
    {
        l->pos += 1;
    }
    else
    {
        while (l->pos < l->größe && l->daten[l->pos] >= '0' && l->daten[l->pos] <= '9')
        {
            l->pos += 1;
        }
    }

    w32 ist_dez = false;
    if (l->pos < l->größe && l->daten[l->pos] == '.')
    {
        ist_dez = true;
        l->pos += 1;
        if (l->pos >= l->größe || l->daten[l->pos] < '0' || l->daten[l->pos] > '9')
        {
            l->fehler = true;
            return NULL;
        }
        while (l->pos < l->größe && l->daten[l->pos] >= '0' && l->daten[l->pos] <= '9')
        {
            l->pos += 1;
        }
    }

    if (l->pos < l->größe && (l->daten[l->pos] == 'e' || l->daten[l->pos] == 'E'))
    {
        ist_dez = true;
        l->pos += 1;
        if (l->pos < l->größe && (l->daten[l->pos] == '+' || l->daten[l->pos] == '-'))
        {
            l->pos += 1;
        }
        if (l->pos >= l->größe || l->daten[l->pos] < '0' || l->daten[l->pos] > '9')
        {
            l->fehler = true;
            return NULL;
        }
        while (l->pos < l->größe && l->daten[l->pos] >= '0' && l->daten[l->pos] <= '9')
        {
            l->pos += 1;
        }
    }

    g64 len = l->pos - start;
    char tmp[128];
    if (len <= 0 || len >= (g64)sizeof(tmp))
    {
        l->fehler = true;
        return NULL;
    }
    memcpy(tmp, l->daten + start, (size_t)len);
    tmp[len] = '\0';

    BIS_json_wert_t* w = bis_json_wert_neu(l->speicher, BIS_JSON_ZAHL);
    if (w == NULL)
    {
        l->fehler = true;
        return NULL;
    }

    w->ist_dezimal = ist_dez;
    if (ist_dez)
    {
        w->dezimal = strtod(tmp, NULL);
        w->ganz = bis_dezimal_nach_ganz(w->dezimal);
    }
    else
    {
        w->ganz = (g64)strtoll(tmp, NULL, 10);
        w->dezimal = (d64)w->ganz;
    }
    return w;
}

static BIS_json_wert_t*
bis_json_wert_lesen(BIS_json_leser_t* l)
{
    bis_json_leerzeichen_überspringen(l);
    if (l->fehler || l->pos >= l->größe)
    {
        l->fehler = true;
        return NULL;
    }

    if (l->tiefe >= BIS_JSON_MAX_TIEFE)
    {
        l->fehler = true;
        return NULL;
    }

    char z = l->daten[l->pos];

    if (z == '"')
    {
        BIS_text_t t = {0};
        if (!bis_json_text_lesen(l, &t))
        {
            return NULL;
        }
        BIS_json_wert_t* w = bis_json_wert_neu(l->speicher, BIS_JSON_TEXT);
        if (w != NULL)
        {
            w->text = t;
        }
        return w;
    }

    if (z == '{')
    {
        l->pos += 1;
        l->tiefe += 1;
        BIS_json_wert_t* obj = bis_json_wert_neu(l->speicher, BIS_JSON_OBJEKT);
        if (obj == NULL)
        {
            l->fehler = true;
            return NULL;
        }

        bis_json_leerzeichen_überspringen(l);
        if (l->pos < l->größe && l->daten[l->pos] == '}')
        {
            l->pos += 1;
            l->tiefe -= 1;
            return obj;
        }

        for (;;)
        {
            bis_json_leerzeichen_überspringen(l);
            BIS_text_t schlüssel = {0};
            if (!bis_json_text_lesen(l, &schlüssel))
            {
                return NULL;
            }
            bis_json_leerzeichen_überspringen(l);
            if (l->pos >= l->größe || l->daten[l->pos] != ':')
            {
                l->fehler = true;
                return NULL;
            }
            l->pos += 1;

            BIS_json_wert_t* wert = bis_json_wert_lesen(l);
            if (l->fehler || wert == NULL)
            {
                return NULL;
            }

            BIS_json_objekt_paar_t paar = {
                .schlüssel = schlüssel,
                .wert = wert,
            };
            bis_sf_hinzufügen(l->speicher, &obj->paare, paar);

            bis_json_leerzeichen_überspringen(l);
            if (l->pos < l->größe && l->daten[l->pos] == ',')
            {
                l->pos += 1;
                continue;
            }
            if (l->pos < l->größe && l->daten[l->pos] == '}')
            {
                l->pos += 1;
                l->tiefe -= 1;
                return obj;
            }
            l->fehler = true;
            return NULL;
        }
    }

    if (z == '[')
    {
        l->pos += 1;
        l->tiefe += 1;
        BIS_json_wert_t* feld = bis_json_wert_neu(l->speicher, BIS_JSON_FELD);
        if (feld == NULL)
        {
            l->fehler = true;
            return NULL;
        }

        bis_json_leerzeichen_überspringen(l);
        if (l->pos < l->größe && l->daten[l->pos] == ']')
        {
            l->pos += 1;
            l->tiefe -= 1;
            return feld;
        }

        for (;;)
        {
            BIS_json_wert_t* elem = bis_json_wert_lesen(l);
            if (l->fehler || elem == NULL)
            {
                return NULL;
            }
            bis_sf_hinzufügen(l->speicher, &feld->elemente, elem);

            bis_json_leerzeichen_überspringen(l);
            if (l->pos < l->größe && l->daten[l->pos] == ',')
            {
                l->pos += 1;
                continue;
            }
            if (l->pos < l->größe && l->daten[l->pos] == ']')
            {
                l->pos += 1;
                l->tiefe -= 1;
                return feld;
            }
            l->fehler = true;
            return NULL;
        }
    }

    if (z == 't' && l->pos + 4 <= l->größe && memcmp(l->daten + l->pos, "true", 4) == 0)
    {
        l->pos += 4;
        BIS_json_wert_t* w = bis_json_wert_neu(l->speicher, BIS_JSON_BOOL);
        if (w != NULL) w->wahrheit = true;
        return w;
    }

    if (z == 'f' && l->pos + 5 <= l->größe && memcmp(l->daten + l->pos, "false", 5) == 0)
    {
        l->pos += 5;
        BIS_json_wert_t* w = bis_json_wert_neu(l->speicher, BIS_JSON_BOOL);
        if (w != NULL) w->wahrheit = false;
        return w;
    }

    if (z == 'n' && l->pos + 4 <= l->größe && memcmp(l->daten + l->pos, "null", 4) == 0)
    {
        l->pos += 4;
        return bis_json_wert_neu(l->speicher, BIS_JSON_NULL);
    }

    if (z == '-' || (z >= '0' && z <= '9'))
    {
        return bis_json_zahl_lesen(l);
    }

    l->fehler = true;
    return NULL;
}

BIS_json_wert_t*
bis_json_parsen(BIS_speicher_t* speicher, BIS_text_t eingabe, w32* ok_erg)
{
    if (ok_erg != NULL)
    {
        *ok_erg = false;
    }
    if (speicher == NULL || eingabe.daten == NULL || eingabe.größe <= 0)
    {
        return NULL;
    }

    BIS_json_leser_t l = {
        .speicher = speicher,
        .daten = eingabe.daten,
        .größe = eingabe.größe,
        .pos = 0,
        .tiefe = 0,
        .fehler = false,
    };

    BIS_json_wert_t* erg = bis_json_wert_lesen(&l);
    bis_json_leerzeichen_überspringen(&l);
    if (l.fehler || erg == NULL || l.pos != l.größe)
    {
        return NULL;
    }

    if (ok_erg != NULL)
    {
        *ok_erg = true;
    }
    return erg;
}

BIS_json_wert_t*
bis_json_objekt_feld(const BIS_json_wert_t* objekt, const char* schlüssel)
{
    if (objekt == NULL || objekt->art != BIS_JSON_OBJEKT || schlüssel == NULL)
    {
        return NULL;
    }

    g64 len = (g64)strlen(schlüssel);
    n64 anz = bis_sf_anzahl(&objekt->paare);
    for (n64 i = 0; i < anz; ++i)
    {
        const BIS_json_objekt_paar_t* p = bis_sf_element(&objekt->paare, i);
        if (p != NULL && p->schlüssel.größe == len && p->schlüssel.daten != NULL &&
            memcmp(p->schlüssel.daten, schlüssel, (size_t)len) == 0)
        {
            return p->wert;
        }
    }
    return NULL;
}

g64
bis_json_feld_anzahl(const BIS_json_wert_t* feld)
{
    if (feld == NULL || feld->art != BIS_JSON_FELD)
    {
        return 0;
    }
    return (g64)bis_sf_anzahl(&feld->elemente);
}

BIS_json_wert_t*
bis_json_feld_element(const BIS_json_wert_t* feld, g64 index)
{
    if (feld == NULL || feld->art != BIS_JSON_FELD || index < 0 || (n64)index >= bis_sf_anzahl(&feld->elemente))
    {
        return NULL;
    }
    return bis_sf_wert(&feld->elemente, (n64)index);
}

BIS_text_t
bis_json_text_wert(const BIS_json_wert_t* wert)
{
    if (wert == NULL || wert->art != BIS_JSON_TEXT)
    {
        return bis_text("");
    }
    return wert->text;
}

g64
bis_json_ganz_wert(const BIS_json_wert_t* wert, g64 standard)
{
    if (wert == NULL || wert->art != BIS_JSON_ZAHL)
    {
        return standard;
    }
    return wert->ganz;
}

w32
bis_json_bool_wert(const BIS_json_wert_t* wert, w32 standard)
{
    if (wert == NULL || wert->art != BIS_JSON_BOOL)
    {
        return standard;
    }
    return wert->wahrheit;
}

// --- JSON-Schreiber ---

static w32
bis_json_schreiber_platz(BIS_json_schreiber_t* s, g64 zusatz)
{
    if (s == NULL || zusatz <= 0)
    {
        return true;
    }

    g64 nötig = s->größe + zusatz + 1;
    if (nötig <= s->kapazität)
    {
        return true;
    }

    g64 neue_kap = s->kapazität > 0 ? s->kapazität * 2 : 512;
    while (neue_kap < nötig)
    {
        neue_kap *= 2;
    }

    char* neu = (char*)s->bs.Anfordern(neue_kap);
    if (neu == NULL)
    {
        return false;
    }

    if (s->daten != NULL)
    {
        if (s->größe > 0)
        {
            memcpy(neu, s->daten, (size_t)s->größe);
        }
        s->bs.Freigeben(s->daten);
    }

    s->daten = neu;
    s->kapazität = neue_kap;
    s->daten[s->größe] = '\0';
    return true;
}

void
bis_json_schreiber_init(BIS_json_schreiber_t* schreiber, BIS_betriebssystem_t bs)
{
    if (schreiber == NULL)
    {
        return;
    }

    memset(schreiber, 0, sizeof(BIS_json_schreiber_t));
    schreiber->bs = bs;
}

void
bis_json_schreiber_zerstören(BIS_json_schreiber_t* schreiber)
{
    if (schreiber == NULL)
    {
        return;
    }

    if (schreiber->daten != NULL && schreiber->bs.Freigeben != NULL)
    {
        schreiber->bs.Freigeben(schreiber->daten);
    }
    schreiber->daten = NULL;
    schreiber->größe = 0;
    schreiber->kapazität = 0;
}

void
bis_json_schreiber_leeren(BIS_json_schreiber_t* schreiber)
{
    if (schreiber == NULL)
    {
        return;
    }

    schreiber->größe = 0;
    if (schreiber->daten != NULL)
    {
        schreiber->daten[0] = '\0';
    }
}

BIS_text_t
bis_json_schreiber_text(const BIS_json_schreiber_t* schreiber)
{
    if (schreiber == NULL || schreiber->daten == NULL || schreiber->größe <= 0)
    {
        return bis_text("");
    }

    BIS_text_t erg = {
        .daten = schreiber->daten,
        .größe = schreiber->größe,
        .länge = bis_text_länge((BIS_text_t){ .daten = schreiber->daten, .größe = schreiber->größe, .länge = 0 }),
    };
    return erg;
}

void
bis_json_schreiber_roh(BIS_json_schreiber_t* schreiber, const char* text, g64 länge)
{
    if (schreiber == NULL || text == NULL || länge <= 0)
    {
        return;
    }
    if (!bis_json_schreiber_platz(schreiber, länge))
    {
        return;
    }
    memcpy(schreiber->daten + schreiber->größe, text, (size_t)länge);
    schreiber->größe += länge;
    schreiber->daten[schreiber->größe] = '\0';
}

void
bis_json_schreiber_cstr(BIS_json_schreiber_t* schreiber, const char* text)
{
    if (text == NULL)
    {
        return;
    }
    bis_json_schreiber_roh(schreiber, text, (g64)strlen(text));
}

void
bis_json_schreiber_zeichen(BIS_json_schreiber_t* schreiber, char z)
{
    bis_json_schreiber_roh(schreiber, &z, 1);
}

void
bis_json_schreiber_str(BIS_json_schreiber_t* schreiber, BIS_text_t text)
{
    bis_json_schreiber_zeichen(schreiber, '"');
    if (text.daten != NULL && text.größe > 0)
    {
        for (g64 i = 0; i < text.größe; ++i)
        {
            unsigned char c = (unsigned char)text.daten[i];
            switch (c)
            {
                case '"':  bis_json_schreiber_roh(schreiber, "\\\"", 2); break;
                case '\\': bis_json_schreiber_roh(schreiber, "\\\\", 2); break;
                case '\b': bis_json_schreiber_roh(schreiber, "\\b", 2);  break;
                case '\f': bis_json_schreiber_roh(schreiber, "\\f", 2);  break;
                case '\n': bis_json_schreiber_roh(schreiber, "\\n", 2);  break;
                case '\r': bis_json_schreiber_roh(schreiber, "\\r", 2);  break;
                case '\t': bis_json_schreiber_roh(schreiber, "\\t", 2);  break;
                default:
                    if (c < 0x20)
                    {
                        char esc[8];
                        int n = snprintf(esc, sizeof(esc), "\\u%04x", (unsigned int)c);
                        if (n > 0) bis_json_schreiber_roh(schreiber, esc, (g64)n);
                    }
                    else
                    {
                        bis_json_schreiber_zeichen(schreiber, (char)c);
                    }
                    break;
            }
        }
    }
    bis_json_schreiber_zeichen(schreiber, '"');
}

void
bis_json_schreiber_schlüssel(BIS_json_schreiber_t* schreiber, const char* schlüssel)
{
    bis_json_schreiber_str(schreiber, bis_text((char*)schlüssel));
    bis_json_schreiber_zeichen(schreiber, ':');
}

void
bis_json_schreiber_ganz(BIS_json_schreiber_t* schreiber, g64 wert)
{
    char buf[32];
    int n = snprintf(buf, sizeof(buf), "%lld", (long long)wert);
    if (n > 0)
    {
        bis_json_schreiber_roh(schreiber, buf, (g64)n);
    }
}

void
bis_json_schreiber_bool(BIS_json_schreiber_t* schreiber, w32 wert)
{
    if (wert)
    {
        bis_json_schreiber_roh(schreiber, "true", 4);
    }
    else
    {
        bis_json_schreiber_roh(schreiber, "false", 5);
    }
}

void
bis_json_schreiber_null(BIS_json_schreiber_t* schreiber)
{
    bis_json_schreiber_roh(schreiber, "null", 4);
}
