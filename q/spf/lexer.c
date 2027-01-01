#include "rt/sss_128.h"
#include "spf/lexer.h"
#include "spf/erweiterung.h"
#include "spf/schlüsselwörter.h"
#include "spf/zeichen.h"
#include "bis/feld.h"

#include <string.h>

static const n8 spf_lexer_ziffern[256] =
{
    ['0'] = 0,
    ['1'] = 1,
    ['2'] = 2,
    ['3'] = 3,
    ['4'] = 4,
    ['5'] = 5,
    ['6'] = 6,
    ['7'] = 7,
    ['8'] = 8,
    ['9'] = 9,
    ['A'] = 10,
    ['B'] = 11,
    ['C'] = 12,
    ['D'] = 13,
    ['E'] = 14,
    ['F'] = 15,
    ['a'] = 10,
    ['b'] = 11,
    ['c'] = 12,
    ['d'] = 13,
    ['e'] = 14,
    ['f'] = 15,
};

// Texte der Glieder aus einem einzigen ASCII-Zeichen, damit nicht jede Klammer ihren eigenen anlegt
#define Z(C)   { (char)(C), '\0' }
#define Z8(C)  Z(C), Z((C) + 1), Z((C) + 2), Z((C) + 3), Z((C) + 4), Z((C) + 5), Z((C) + 6), Z((C) + 7)
#define Z32(C) Z8(C), Z8((C) + 8), Z8((C) + 16), Z8((C) + 24)
static const char spf_lexer_ascii[128][2] = { Z32(0), Z32(32), Z32(64), Z32(96) };
#undef Z32
#undef Z8
#undef Z

static SPF_glied_t
spf_lexer_glied_erzeugen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, g32 art, SPF_spanne_t spanne)
{
    g64 id = ++lexer->nächste_glied_id;
    const char* daten = spf_spanne_daten(spanne);
    if (spanne.länge == 1 && daten != NULL && (n8)daten[0] < 0x80)
    {
        BIS_text_t text = { .daten = (char*)spf_lexer_ascii[(n8)daten[0]], .größe = 1, .länge = 1 };
        return spf_glied_mit_text(id, art, spanne, text);
    }
    SPF_glied_t erg = spf_glied(speicher, art, spanne);
    erg.id = id;
    return erg;
}

// Die folgenden Helfer überspringen ganze Läufe byteweise. Das geht, weil kein Byte eines mehrteiligen Zeichens wie
// ASCII aussieht, und spart je Zeichen ein SPF_zeichen_t. Ein '\0' im Text gilt wie sein Ende.

// Bis zum nächsten `a`, `b` oder '\0'
static SPF_zeichen_t
spf_lexer_weiter_bis(SPF_lexer_t* lexer, char a, char b)
{
    const char* daten = lexer->inhalt.daten;
    g64 i = (g64)lexer->index;
    while (i < lexer->inhalt.größe && daten[i] != a && daten[i] != b && daten[i] != '\0')
    {
        i += 1;
    }
    lexer->index = (n32)i;
    return spf_lexer_nächstes_zeichen(lexer, 0);
}

// Über Buchstaben, Ziffern und '_' aus ASCII
static SPF_zeichen_t
spf_lexer_weiter_im_wort(SPF_lexer_t* lexer)
{
    const char* daten = lexer->inhalt.daten;
    g64 i = (g64)lexer->index;
    for (; i < lexer->inhalt.größe; ++i)
    {
        char c = daten[i];
        if (!((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'))
        {
            break;
        }
    }
    lexer->index = (n32)i;
    return spf_lexer_nächstes_zeichen(lexer, 0);
}

SPF_lexer_t*
spf_lexer(BIS_speicher_t* speicher, BIS_text_t quelle, BIS_text_t inhalt)
{
    SPF_lexer_t* erg = speicher->Anfordern(speicher, sizeof(SPF_lexer_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->index = 0;
    erg->quelle = quelle;
    erg->inhalt = inhalt;
    erg->quelle_daten = spf_quelle_erstellen(speicher);
    spf_quelle_init(speicher, erg->quelle_daten, 0, quelle, inhalt);
    erg->intern = NULL;
    erg->nächste_glied_id = 0;
    erg->tiefe = 0;
    erg->vorlage = false;
    bis_sf_init(&erg->aktive);
    erg->diagnostik.meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));

    return erg;
}

// Der Kopf einer Datei: eine Folge von `#erweiterung "name".`
typedef enum LEX_kopf_e
{
    LEX_KOPF_ANFANG = 0,
    LEX_KOPF_RAUTE,
    LEX_KOPF_WORT,
    LEX_KOPF_NAME, // eben gelesen
    LEX_KOPF_ENDE,
} LEX_kopf_e;

static LEX_kopf_e
spf_lexer_kopf_weiter(LEX_kopf_e kopf, w32 jederzeit, const SPF_glied_t* g)
{
    if ((kopf == LEX_KOPF_ANFANG || kopf == LEX_KOPF_NAME || (kopf == LEX_KOPF_ENDE && jederzeit)) && g->art == SPF_GLIED_RAUTE)
    {
        return LEX_KOPF_RAUTE;
    }
    if (kopf == LEX_KOPF_NAME && g->art == SPF_GLIED_PUNKT)
    {
        return LEX_KOPF_ANFANG;
    }
    if (kopf == LEX_KOPF_RAUTE && g->art == SPF_GLIED_BEZEICHNER &&
        bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_ERWEITERUNG)))
    {
        return LEX_KOPF_WORT;
    }
    return kopf == LEX_KOPF_WORT && g->art == SPF_GLIED_TEXT ? LEX_KOPF_NAME : LEX_KOPF_ENDE;
}

// `#erweiterung` selbst kann keine Erweiterung an sich ziehen
static w32
spf_lexer_steht_erweiterung(const SPF_lexer_t* lexer)
{
    BIS_text_t wort = bis_text(SCHLÜSSELWORT_ERWEITERUNG);
    const char* hier = lexer->inhalt.daten + lexer->index;
    return lexer->inhalt.größe - (g64)lexer->index > wort.größe && hier[0] == '#' &&
        memcmp(hier + 1, wort.daten, (size_t)wort.größe) == 0;
}

// Unwahr, wenn ein Empfänger abbricht
static w32
lexer_glieder_bekanntgeben(SPF_schöpfer_t* schöpfer, const SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t) glieder, g32 ab)
{
    w32 weiter = true;
    for (g32 i = ab; schöpfer->empfänger.stamm != NULL && weiter && i < bis_feld_anzahl(glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        weiter = spf_schöpfer_glied_erstellt(schöpfer, lexer->quelle, g) != SPF_EREIGNIS_ANTWORT_ABBRECHEN;
    }
    return weiter;
}

BIS_Feld(SPF_glied_t*)
spf_lexer_starten(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, g32 position)
{
    BIS_Feld(SPF_glied_t) erg = bis_feld_zgr(schöpfer->pspeicher, sizeof(SPF_glied_t));

    lexer->index = position >= 0 ? (n32)position : 0;
    if (lexer->intern == NULL)
    {
        lexer->intern = schöpfer->intern;
    }

    if (spf_schöpfer_lexen_begonnen(schöpfer, lexer->quelle) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return erg;
    }

    spf_erweiterungen_datei_beginnen(schöpfer, lexer);
    LEX_kopf_e kopf = position <= 0 ? LEX_KOPF_ANFANG : LEX_KOPF_ENDE;
    // In der REPL kommt eine Eingabe nach der anderen dazu, und jede darf Erweiterungen einschalten
    w32 jederzeit = schöpfer->wachsende_quelle.größe > 0 && bis_text_ist_gleich(schöpfer->wachsende_quelle, lexer->quelle);
    g32 kopf_gelesen = 0;
    BIS_text_t fehlende_meldung = bis_text("");
    SPF_spanne_t fehlende_spanne = spf_spanne();
    BIS_text_t endung = position <= 0 ? spf_erweiterung_endung(schöpfer->pspeicher, lexer->quelle) : bis_text("");
    w32 weiter = true;
    if (endung.größe > 0)
    {
        // Diese Datei liest ein Frontend. Danach fehlt nur noch das Glied für ihr Ende
        kopf = LEX_KOPF_ENDE;
        fehlende_meldung = spf_erweiterung_datei_lexen(schöpfer, lexer, endung, &erg, &fehlende_spanne);
        weiter = lexer_glieder_bekanntgeben(schöpfer, lexer, erg, 0);
    }
    while (weiter)
    {
        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            break;
        }
        // Eine Erweiterung steht bereit, bevor das erste Zeichen hinter ihrer Zeile gelesen wird
        for (g32 i = kopf_gelesen; (jederzeit || kopf != LEX_KOPF_ENDE) && i < bis_feld_anzahl(erg); ++i)
        {
            const SPF_glied_t* g = bis_feld_zgr_element(erg, i);
            kopf = spf_lexer_kopf_weiter(kopf, jederzeit, g);
            kopf_gelesen = i + 1;
            if (kopf == LEX_KOPF_NAME)
            {
                BIS_text_t meldung = spf_erweiterung_einschalten(schöpfer, lexer, g->text);
                if (meldung.größe > 0 && fehlende_meldung.größe == 0)
                {
                    fehlende_meldung = meldung;
                    fehlende_spanne = g->spanne;
                }
            }
        }
        spf_lexer_leerzeichen_einlesen(lexer);
        SPF_zeichen_t z = spf_lexer_nächstes_zeichen(lexer, 0);
        g32 vorher = bis_feld_anzahl(erg);
        weiter = ((kopf == LEX_KOPF_ENDE || kopf == LEX_KOPF_ANFANG) && z.codepunkt != '\0' &&
                !spf_lexer_steht_erweiterung(lexer) && spf_erweiterung_auslösen(schöpfer, lexer, &erg))
            || spf_lexer_glied_einlesen(schöpfer->pspeicher, lexer, &erg, z);
        weiter = weiter && lexer_glieder_bekanntgeben(schöpfer, lexer, erg, vorher);
    }

    // Ohne ihre Erweiterung wären alle anderen Fehler der Datei nur Folgen
    if (fehlende_meldung.größe > 0)
    {
        spf_diagnostik_meldungen_löschen(&lexer->diagnostik);
        spf_diagnostik_melden_fehler(schöpfer->pspeicher, &lexer->diagnostik, fehlende_spanne,
            spf_fehler(schöpfer->pspeicher, fehlende_meldung, SPF_FEHLER_KENNUNG_ERWEITERUNG));
    }

    spf_schöpfer_lexen_beendet(schöpfer, lexer->quelle);

    return erg;
}

w32
spf_lexer_glied_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_feld_t* glieder, SPF_zeichen_t z)
{
    SPF_zeichen_t anfang = z;
    if (z.codepunkt == '\0')
    {
        spf_lexer_ende_einlesen(speicher, lexer, glieder, anfang);
        return 0;
    }

    else if (z.codepunkt == '@')
    {
        SPF_zeichen_t nächste = spf_lexer_nächstes_zeichen(lexer, 1);
        if (spf_zeichen_ist_letter(nächste) || spf_zeichen_ist_emoji(nächste) || nächste.codepunkt == '_')
        {
            SPF_zeichen_t bez_anfang = spf_lexer_weiter(lexer, 1);
            SPF_zeichen_t cur = bez_anfang;
            while (spf_zeichen_ist_letter(cur)
            ||     spf_zeichen_ist_emoji(cur)
            ||     spf_zeichen_ist_ziffer(cur)
            ||     spf_zeichen_ist_zwj(cur)
            ||     spf_zeichen_ist_kombo(cur)
            ||     cur.codepunkt == '_')
            {
                cur = spf_lexer_weiter(lexer, 1);
            }

            SPF_spanne_t bez_spanne = spf_spanne_zeichen(bez_anfang, cur);
            SPF_spanne_t gesamt_spanne = spf_spanne_zeichen(anfang, cur);
            BIS_text_t text = (lexer->intern != NULL && spf_spanne_daten(bez_spanne) != NULL && bez_spanne.länge > 0)
                ? bis_intern_bereich(speicher, lexer->intern, spf_spanne_daten(bez_spanne), bez_spanne.länge)
                : spf_spanne_text_kopieren(speicher, bez_spanne);

            SPF_glied_t glied = spf_glied_mit_text(++lexer->nächste_glied_id, SPF_GLIED_BEZEICHNER, gesamt_spanne, text);
            glied.ist_eskapiert = true;
            bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
        }
        else
        {
            spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_KLAMMERAFFE, anfang);
        }
    }

    else if (z.codepunkt == '$' && lexer->vorlage && spf_zeichen_ist_ziffer(spf_lexer_nächstes_zeichen(lexer, 1)))
    {
        g32 nummer = 0;
        SPF_zeichen_t cur = spf_lexer_weiter(lexer, 1);
        for (; spf_zeichen_ist_ziffer(cur); cur = spf_lexer_weiter(lexer, 1))
        {
            nummer = nummer < 1000 ? nummer * 10 + (g32)(cur.codepunkt - '0') : nummer;
        }
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_EINSATZ, spf_spanne_zeichen(anfang, cur));
        glied.einsatz = nummer;
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }

    else if (z.codepunkt == '.')
    {
        spf_lexer_punkt_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == ',')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_KOMMA, anfang);
    }

    else if (z.codepunkt == ':')
    {
        spf_lexer_doppelpunkt_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == ';')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_STRICHPUNKT, anfang);
    }

    else if (z.codepunkt == '|')
    {
        spf_lexer_balken_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '(')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_RKLAMMER_AUF, anfang);
    }

    else if (z.codepunkt == ')')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_RKLAMMER_ZU, anfang);
    }

    else if (z.codepunkt == '[')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_EKLAMMER_AUF, anfang);
    }

    else if (z.codepunkt == ']')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_EKLAMMER_ZU, anfang);
    }

    else if (z.codepunkt == '{')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_GKLAMMER_AUF, anfang);
    }

    else if (z.codepunkt == '}')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_GKLAMMER_ZU, anfang);
    }

    else if (z.codepunkt == '+')
    {
        spf_lexer_plus_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '-')
    {
        spf_lexer_minus_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '*')
    {
        spf_lexer_stern_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '/')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_PISA, anfang);
    }

    else if (z.codepunkt == '#')
    {
        spf_lexer_raute_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '?')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_FRAGEZEICHEN, anfang);
    }

    else if (z.codepunkt == '!')
    {
        spf_lexer_ausrufezeichen_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '%')
    {
        spf_lexer_prozent_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '&')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_KAUFMANNSUND, anfang);
    }

    else if (z.codepunkt == '~')
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_TILDE, anfang);
    }

    else if (z.codepunkt == '=')
    {
        spf_lexer_zuweisung_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '<')
    {
        spf_lexer_kleinerals_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == '>')
    {
        spf_lexer_größerals_einlesen(speicher, lexer, glieder, anfang);
    }

    else if (z.codepunkt == 0x2228) // ∨
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_LODER, anfang);
    }

    else if (z.codepunkt == 0x2227) // ∧
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_LUND, anfang);
    }

    else if (z.codepunkt == 0x00AC) // ¬
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_NEGATION, anfang);
    }

    else if (z.codepunkt == 0x2260) // ≠
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_ILLEGAL, anfang);
    }

    // INFO: text (» oder ")
    else if (z.codepunkt == 0x00BB || z.codepunkt == '"')
    {
        spf_lexer_text_einlesen(speicher, lexer, glieder, anfang);
    }

    // INFO: bezeichner
    else if (spf_zeichen_ist_letter(z) || spf_zeichen_ist_emoji(z) || z.codepunkt == '_')
    {
        spf_lexer_bezeichner_einlesen(speicher, lexer, glieder, anfang);
    }

    // INFO: zahlen
    else if (spf_zeichen_ist_ziffer(z))
    {
        spf_lexer_zahl_einlesen(speicher, lexer, glieder, anfang);
    }
    else
    {
        spf_lexer_einfaches_glied_einlesen(speicher, lexer, glieder, SPF_GLIED_ILLEGAL, anfang);
    }

    return 1;
}

void
spf_lexer_leerzeichen_einlesen(SPF_lexer_t* lexer)
{
    const char* daten = lexer->inhalt.daten;
    while (daten != NULL && (g64)lexer->index < lexer->inhalt.größe)
    {
        char c = daten[lexer->index];
        if (c != ' ' && c != '\n' && c != '\r' && c != '\t')
        {
            break;
        }
        lexer->index += 1;
    }
}

SPF_zeichen_t
spf_lexer_nächstes_zeichen(SPF_lexer_t* lexer, g16 versatz)
{
    g32 byte_index = (g32)lexer->index + (g32)versatz;

    if (lexer->inhalt.daten == NULL || byte_index >= (g32)lexer->inhalt.größe || byte_index < 0)
    {
        g32 eof_versatz = byte_index < 0 ? 0 : (g32)lexer->inhalt.größe;
        SPF_zeichen_t erg = {0};
        erg.text = lexer->inhalt;
        erg.quelldatei = lexer->quelle;
        erg.versatz = eof_versatz;
        erg.codepunkt = '\0';
        erg.byte_länge = 1;
        return erg;
    }

    // O(1) Slice statt O(N)-Scan des gesamten Dateirests
    g64 rest = lexer->inhalt.größe - (g64)byte_index;
    n8* bytes = (n8*)(lexer->inhalt.daten + byte_index);
    g8 zeichen_länge = 1;

    if ((bytes[0] & 0x80) == 0)
    {
        return (SPF_zeichen_t){
            .quelldatei = lexer->quelle,
            .codepunkt = bytes[0],
            .text = lexer->inhalt,
            .versatz = byte_index,
            .byte_länge = 1,
        };
    }
    else if ((bytes[0] & 0xE0) == 0xC0)
    {
        zeichen_länge = 2;
    }
    else if ((bytes[0] & 0xF0) == 0xE0)
    {
        zeichen_länge = 3;
    }
    else if ((bytes[0] & 0xF8) == 0xF0)
    {
        zeichen_länge = 4;
    }

    if ((g64)zeichen_länge > rest)
    {
        zeichen_länge = 1;
    }

    BIS_text_t zeichen_slice = {
        .daten = lexer->inhalt.daten + byte_index,
        .größe = zeichen_länge,
        .länge = 1,
    };

    return spf_zeichen_mit_daten(
        zeichen_slice,
        byte_index,
        zeichen_länge,
        lexer->quelle,
        lexer->inhalt);
}

SPF_zeichen_t
spf_lexer_weiter(SPF_lexer_t *lexer, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        if ((g64)lexer->index >= lexer->inhalt.größe)
        {
            break;
        }
        g8 schritt = 1;
        if (lexer->inhalt.daten != NULL && ((n8)lexer->inhalt.daten[lexer->index] & 0x80) != 0)
        {
            schritt = spf_lexer_nächstes_zeichen(lexer, 0).byte_länge;
        }
        if (schritt <= 0)
        {
            schritt = 1;
        }
        lexer->index += (n32)schritt;
    }

    return spf_lexer_nächstes_zeichen(lexer, 0);
}

void
spf_lexer_punkt_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '.')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        if (nach.codepunkt == '=')
        {
            SPF_zeichen_t ende = spf_lexer_weiter(lexer, 1);
            SPF_spanne_t spanne = spf_spanne_zeichen(anfang, ende);
            SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PUNKT_PUNKT_GLEICH, spanne);
            bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
        }
        else
        {
            SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
            SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PUNKT_PUNKT, spanne);
            bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
        }
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PUNKT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_doppelpunkt_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ZUWEISUNG_DOPPELPUNKT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_DOPPELPUNKT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_balken_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '>')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_DREIECK_RECHTS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_BALKEN, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_plus_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ZUWEISUNG_PLUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '%')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PLUS_PROZENT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PLUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_minus_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '>')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PFEIL, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ZUWEISUNG_MINUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '%')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_MINUS_PROZENT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_MINUS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_stern_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ZUWEISUNG_STERN, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '%')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_STERN_PROZENT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_STERN, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_prozent_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ZUWEISUNG_PROZENT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_PROZENT, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_raute_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    // INFO: kommentare
    if (z.codepunkt == '#')
    {
        z = spf_lexer_weiter(lexer, 1);

        g32 rekursion = 1;

        if (z.codepunkt == '(')
        {
            z = spf_lexer_weiter(lexer, 1);

            while (rekursion > 0)
            {
                if (z.codepunkt == '\0')
                {
                    SPF_fehler_t* fehler = spf_fehler(
                        speicher,
                        bis_text("Mehrzeilenkommentar wurde nicht geschlossen (erwartet '##)')."),
                        SPF_FEHLER_KENNUNG_GLIED_ERWARTET);
                    spf_diagnostik_melden_fehler(speicher, &lexer->diagnostik, spf_spanne_zeichen(anfang, z), fehler);
                    break;
                }

                if (z.codepunkt == '#' &&
                    spf_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                    spf_lexer_nächstes_zeichen(lexer, 2).codepunkt == ')')
                {
                    z = spf_lexer_weiter(lexer, 3);
                    rekursion--;
                }
                else if (z.codepunkt == '#' &&
                         spf_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                         spf_lexer_nächstes_zeichen(lexer, 2).codepunkt == '(')
                {
                    z = spf_lexer_weiter(lexer, 3);
                    rekursion++;
                }
                else if (z.codepunkt == '#' &&
                         spf_lexer_nächstes_zeichen(lexer, 1).codepunkt == '#' &&
                         spf_lexer_nächstes_zeichen(lexer, 2).codepunkt == '>')
                {
                    z = spf_lexer_weiter(lexer, 3);
                    // INFO: aktive Zeile im Blockkommentar bis Zeilenende als Glieder einlesen
                    while (z.codepunkt != '\0' && z.codepunkt != '\n' && z.codepunkt != '\r')
                    {
                        if (z.codepunkt == ' ' || z.codepunkt == '\t')
                        {
                            z = spf_lexer_weiter(lexer, 1);
                            continue;
                        }
                        spf_lexer_glied_einlesen(speicher, lexer, glieder, z);
                        z = spf_lexer_nächstes_zeichen(lexer, 0);
                    }
                }
                else
                {
                    spf_lexer_weiter(lexer, 1);
                    z = spf_lexer_weiter_bis(lexer, '#', '#');
                }
            }
        }
        else
        {
            // Einzeiliger Kommentar
            spf_lexer_weiter_bis(lexer, '\n', '\r');
        }
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_RAUTE, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_ausrufezeichen_einlesen(BIS_speicher_t *speicher, SPF_lexer_t *lexer, BIS_feld_t *glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_UNGLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_AUSRUFEZEICHEN, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_zuweisung_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_GLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '>')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_FOLGERUNG, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ZUWEISUNG, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_kleinerals_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_KLEINER_GLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == '|')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_DREIECK_LINKS, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_KLEINER, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_größerals_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter(lexer, 1);

    if (z.codepunkt == '=')
    {
        SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_GRÖẞER_GLEICH, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_GRÖẞER, spanne);
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

static BIS_text_t
spf_lexer_text_escapes_dekodieren(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    if (spanne.länge <= 0 || spf_spanne_daten(spanne) == NULL)
    {
        char* leer = speicher->Anfordern(speicher, 1);
        if (leer != NULL)
        {
            leer[0] = '\0';
        }
        return (BIS_text_t){ .daten = leer != NULL ? leer : "", .größe = 0, .länge = 0 };
    }

    char* ziel = speicher->Anfordern(speicher, (g64)spanne.länge + 1);
    if (ziel == NULL)
    {
        return (BIS_text_t){ .daten = "", .größe = 0, .länge = 0 };
    }

    const char* src = spf_spanne_daten(spanne);
    g32 w = 0;
    for (g32 i = 0; i < spanne.länge; ++i)
    {
        if (src[i] == '\\' && (i + 1) < spanne.länge)
        {
            i += 1;
            switch (src[i])
            {
                case 'n':  ziel[w++] = '\n'; break;
                case 'r':  ziel[w++] = '\r'; break;
                case 't':  ziel[w++] = '\t'; break;
                case '0':  ziel[w++] = '\0'; break;
                case '\\': ziel[w++] = '\\'; break;
                case '"':  ziel[w++] = '"';  break;
                default:
                    ziel[w++] = src[i];
                    break;
            }
        }
        else
        {
            ziel[w++] = src[i];
        }
    }

    ziel[w] = '\0';
    BIS_text_t erg = { .daten = ziel, .größe = w, .länge = 0 };
    erg.länge = bis_text_länge(erg);
    return erg;
}

void
spf_lexer_text_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = anfang;

    n32 abschluss = (z.codepunkt == 0x00BB) ? 0x00AB : '"'; // » ... « oder " ... "

    z = spf_lexer_weiter(lexer, 1);
    SPF_zeichen_t inhalt_anfang = z;

    while (z.codepunkt != abschluss && z.codepunkt != '\0')
    {
        if (z.codepunkt == '\\')
        {
            z = spf_lexer_weiter(lexer, 1);
            if (z.codepunkt == '\0')
            {
                break;
            }
        }

        z = spf_lexer_weiter(lexer, 1);
    }

    SPF_zeichen_t inhalt_ende = z;
    if (z.codepunkt == abschluss)
    {
        spf_lexer_weiter(lexer, 1);
    }
    else
    {
        SPF_fehler_t* fehler = spf_fehler(
            speicher,
            bis_text("Textliteral wurde nicht geschlossen."),
            SPF_FEHLER_KENNUNG_GLIED_ERWARTET);
        spf_diagnostik_melden_fehler(speicher, &lexer->diagnostik, spf_spanne_zeichen(anfang, inhalt_ende), fehler);
    }

    BIS_text_t dekodiert = spf_lexer_text_escapes_dekodieren(speicher, spf_spanne_zeichen(inhalt_anfang, inhalt_ende));
    // Die Anführungszeichen gehören dazu, damit der Quelltext eines Knotens am Rand vollständig ist
    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, spf_lexer_nächstes_zeichen(lexer, 0));
    SPF_glied_t glied = spf_glied_mit_text(++lexer->nächste_glied_id, SPF_GLIED_TEXT, spanne, dekodiert);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
spf_lexer_bezeichner_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_zeichen_t z = spf_lexer_weiter_im_wort(lexer);

    while (spf_zeichen_ist_letter(z)
    ||     spf_zeichen_ist_emoji(z)
    ||     spf_zeichen_ist_ziffer(z)
    ||     spf_zeichen_ist_zwj(z)
    ||     spf_zeichen_ist_kombo(z)
    ||     z.codepunkt == '_')
    {
        spf_lexer_weiter(lexer, 1);
        z = spf_lexer_weiter_im_wort(lexer);
    }

    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
    BIS_text_t text = (lexer->intern != NULL && spf_spanne_daten(spanne) != NULL && spanne.länge > 0)
        ? bis_intern_bereich(speicher, lexer->intern, spf_spanne_daten(spanne), spanne.länge)
        : spf_spanne_text_kopieren(speicher, spanne);

    SPF_glied_t glied = spf_glied_mit_text(++lexer->nächste_glied_id, SPF_GLIED_BEZEICHNER, spanne, text);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

// wert = wert * basis + ziffer in 128 Bit
static void
spf_lexer_ziffer_anfügen(sss_u128* wert, n64 basis, n64 ziffer, w32* zu_groß)
{
    int überlauf = 0;
    sss_u128 produkt = sss_128_mul(*wert, sss_128_neu(basis, 0), &überlauf);
    sss_u128 summe = sss_128_add(produkt, sss_128_neu(ziffer, 0));
    *zu_groß = *zu_groß || überlauf || sss_128_vergleich(summe, produkt, 0) < 0;
    *wert = summe;
}

static void
spf_lexer_zahl_zu_groß(BIS_speicher_t* speicher, SPF_lexer_t* lexer, SPF_spanne_t spanne)
{
    SPF_fehler_t* fehler = spf_fehler(
        speicher, bis_text("Die Zahl ist zu groß."), SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK);
    spf_diagnostik_melden_fehler(speicher, &lexer->diagnostik, spanne, fehler);
}

void
spf_lexer_zahl_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    sss_u128 wert = { 0, 0 };
    w32 zu_groß = false;
    SPF_zeichen_t z = anfang;
    char ziffern[1024]; // Schreibweise für die korrekte Rundung von Dezimalzahlen
    g32 ziffern_anzahl = 0;
    w32 abgeschnitten = false;

    while (spf_zeichen_ist_ziffer(z) || z.codepunkt == '_')
    {
        if (z.codepunkt == '_')
        {
            z = spf_lexer_weiter(lexer, 1);
            continue;
        }

        n64 ziffer = (n64)spf_lexer_ziffern[z.codepunkt];
        spf_lexer_ziffer_anfügen(&wert, 10, ziffer, &zu_groß);
        if (ziffern_anzahl < 512) ziffern[ziffern_anzahl++] = (char)('0' + ziffer);
        else abgeschnitten = true;
        z = spf_lexer_weiter(lexer, 1);
    }

    if (z.codepunkt == 'b')
    {
        z = spf_lexer_weiter(lexer, 1);
        n32 basis = wert.hi != 0 || wert.lo > 16 || zu_groß ? 0 : (n32)wert.lo;
        wert = sss_128_neu(0, 0);
        zu_groß = false;

        if (basis < 2 || basis > 16)
        {
            SPF_fehler_t* fehler = spf_fehler(
                speicher,
                bis_text("Ungültige Zahlenbasis (erlaubt: 2 bis 16)."),
                SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK);
            spf_diagnostik_melden_fehler(speicher, &lexer->diagnostik, spf_spanne_zeichen(anfang, z), fehler);
        }

        while (spf_zeichen_ist_letter(z) || spf_zeichen_ist_ziffer(z) || z.codepunkt == '_')
        {
            if (z.codepunkt == '_')
            {
                z = spf_lexer_weiter(lexer, 1);
                continue;
            }

            if (z.codepunkt >= 128)
            {
                break;
            }

            char aktuelles_zeichen = (char)z.codepunkt;
            uint32_t ziffer_wert = 0;

            if (aktuelles_zeichen >= '0' && aktuelles_zeichen <= '9')
            {
                ziffer_wert = spf_lexer_ziffern[(n8)aktuelles_zeichen];
            }
            else if (aktuelles_zeichen >= 'a' && aktuelles_zeichen <= 'f')
            {
                ziffer_wert = spf_lexer_ziffern[(n8)aktuelles_zeichen];
            }
            else if (aktuelles_zeichen >= 'A' && aktuelles_zeichen <= 'F')
            {
                ziffer_wert = spf_lexer_ziffern[(n8)aktuelles_zeichen];
            }
            else
            {
                break;
            }

            if (basis >= 2 && ziffer_wert >= basis)
            {
                break;
            }

            spf_lexer_ziffer_anfügen(&wert, basis, ziffer_wert, &zu_groß);
            z = spf_lexer_weiter(lexer, 1);
        }

        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        if (zu_groß) spf_lexer_zahl_zu_groß(speicher, lexer, spanne);
        SPF_glied_t glied = spf_glied_ganzzahl(speicher, spanne, (g64)wert.lo, (g32)basis);
        glied.gz.hoch = (g64)wert.hi;
        glied.id = ++lexer->nächste_glied_id;
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
    else if (z.codepunkt == ',')
    {
        SPF_zeichen_t nach_komma = spf_lexer_nächstes_zeichen(lexer, 1);
        if (spf_zeichen_ist_ziffer(nach_komma))
        {
            z = spf_lexer_weiter(lexer, 1);

            ziffern[ziffern_anzahl++] = '.';
            while (spf_zeichen_ist_ziffer(z) || z.codepunkt == '_')
            {
                if (z.codepunkt == '_')
                {
                    z = spf_lexer_weiter(lexer, 1);
                    continue;
                }

                if (ziffern_anzahl < (g32)sizeof(ziffern) - 1)
                {
                    ziffern[ziffern_anzahl++] = (char)('0' + spf_lexer_ziffern[z.codepunkt]);
                }
                z = spf_lexer_weiter(lexer, 1);
            }

            SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
            ziffern[ziffern_anzahl] = '\0';
            if (abgeschnitten) spf_lexer_zahl_zu_groß(speicher, lexer, spanne);
            SPF_glied_t glied = spf_glied_dezimalzahl(speicher, spanne, strtod(ziffern, NULL));
            glied.id = ++lexer->nächste_glied_id;
            bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
        }
        else
        {
            SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
            if (zu_groß) spf_lexer_zahl_zu_groß(speicher, lexer, spanne);
            SPF_glied_t glied = spf_glied_ganzzahl(speicher, spanne, (g64)wert.lo, 10);
            glied.gz.hoch = (g64)wert.hi;
            glied.id = ++lexer->nächste_glied_id;
            bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
        }
    }
    else
    {
        SPF_spanne_t spanne = spf_spanne_zeichen(anfang, z);
        if (zu_groß) spf_lexer_zahl_zu_groß(speicher, lexer, spanne);
        SPF_glied_t glied = spf_glied_ganzzahl(speicher, spanne, (g64)wert.lo, 10);
        glied.gz.hoch = (g64)wert.hi;
        glied.id = ++lexer->nächste_glied_id;
        bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
    }
}

void
spf_lexer_ende_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang)
{
    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, anfang);
    SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, SPF_GLIED_ENDE, spanne);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}

void
spf_lexer_einfaches_glied_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, g32 art, SPF_zeichen_t anfang)
{
    SPF_zeichen_t nach = spf_lexer_weiter(lexer, 1);
    SPF_spanne_t spanne = spf_spanne_zeichen(anfang, nach);
    SPF_glied_t glied = spf_lexer_glied_erzeugen(speicher, lexer, art, spanne);
    bis_feld_zgr_hinzufügen(speicher, glieder, &glied);
}
