#include "spf/verzeichnis.h"

#include <stdlib.h>
#include <string.h>

#include "spf/glied.h"
#include "spf/lexer.h"

// So viele Glieder hinter dem Anker darf der Name höchstens stehen
#define SPF_VERZEICHNIS_SUCHWEITE 64

typedef struct SPF_verzeichnis_datei_t
{
    BIS_text_t name;
    BIS_Feld(SPF_glied_t*) glieder;
    w32 lesbar;
} SPF_verzeichnis_datei_t;

typedef BIS_SegmentFeld(SPF_verzeichnis_datei_t) SPF_verzeichnis_dateien_t;

SPF_verzeichnis_t*
spf_verzeichnis(BIS_speicher_t* speicher)
{
    SPF_verzeichnis_t* erg = speicher->Anfordern(speicher, sizeof(SPF_verzeichnis_t));
    if (erg == NULL)
    {
        return NULL;
    }

    erg->speicher = speicher;
    bis_sf_init(&erg->meldungen);
    bis_sf_init(&erg->stellen);

    return erg;
}

void
spf_verzeichnis_melden(
    SPF_verzeichnis_t* verzeichnis,
    BIS_text_t name,
    SPF_spanne_t anker,
    SPF_spanne_t dekl_anker,
    g32 art,
    struct SEM_datentyp_t* datentyp)
{
    BIS_text_t rahmen = bis_text(SPF_QUELLE_ANPASSEN);
    // Eingefügter Code steht in keiner Datei, in der jemand umbenennen oder nachsehen könnte
    if (verzeichnis == NULL || name.größe <= 0 || anker.von.erzeugt || dekl_anker.von.erzeugt ||
        spf_stelle_eingefügt(&anker.von) != NULL || spf_stelle_eingefügt(&dekl_anker.von) != NULL ||
        spf_stelle_datei(&anker.von).daten == NULL || bis_text_ist_gleich(spf_stelle_datei(&anker.von), rahmen) ||
        bis_text_ist_gleich(spf_stelle_datei(&dekl_anker.von), rahmen))
    {
        return;
    }

    SPF_name_meldung_t meldung = {
        .name = name,
        .anker = anker,
        .dekl_anker = dekl_anker,
        .art = art,
        .datentyp = datentyp,
    };
    bis_sf_hinzufügen(verzeichnis->speicher, &verzeichnis->meldungen, meldung);
}

void
spf_verzeichnis_gruppe(
    SPF_verzeichnis_t* verzeichnis,
    BIS_text_t name,
    SPF_spanne_t anker,
    SPF_spanne_t gruppe_anker)
{
    if (verzeichnis == NULL || name.größe <= 0 || anker.von.erzeugt || spf_stelle_eingefügt(&anker.von) != NULL ||
        spf_stelle_datei(&anker.von).daten == NULL)
    {
        return;
    }

    SPF_name_meldung_t meldung = {
        .name = name,
        .anker = anker,
        .dekl_anker = anker,
        .art = SPF_NAME_METHODE,
        .gruppe_anker = gruppe_anker,
    };
    bis_sf_hinzufügen(verzeichnis->speicher, &verzeichnis->meldungen, meldung);
}

static w32
spf_verzeichnis_pfade_gleich(BIS_text_t a, BIS_text_t b)
{
    if (a.daten == NULL || b.daten == NULL || a.größe != b.größe)
    {
        return false;
    }
    for (g64 i = 0; i < a.größe; ++i)
    {
        char ca = a.daten[i] == '\\' ? '/' : a.daten[i];
        char cb = b.daten[i] == '\\' ? '/' : b.daten[i];
        if (ca != cb)
        {
            return false;
        }
    }
    return true;
}

static SPF_verzeichnis_datei_t*
spf_verzeichnis_datei(
    SPF_verzeichnis_t* verzeichnis,
    SPF_schöpfer_t* schöpfer,
    SPF_verzeichnis_dateien_t* dateien,
    BIS_text_t name,
    const BIS_text_t* inhalt)
{
    for (n64 i = 0; i < bis_sf_anzahl(dateien); ++i)
    {
        SPF_verzeichnis_datei_t* d = bis_sf_element(dateien, i);
        if (spf_verzeichnis_pfade_gleich(d->name, name))
        {
            return d;
        }
    }

    BIS_speicher_t* speicher = verzeichnis->speicher;
    SPF_verzeichnis_datei_t neu = { .name = name };
    BIS_text_t text = {0};

    if (inhalt != NULL)
    {
        text = *inhalt;
        neu.lesbar = true;
    }
    else
    {
        BIS_datei_t datei = {0};
        if (spf_schöpfer_datei_einlesen(schöpfer, speicher, name, &datei))
        {
            text = datei.inhalt;
            neu.lesbar = true;
        }
    }

    if (neu.lesbar)
    {
        SPF_lexer_t* lexer = spf_lexer(speicher, name, text);
        neu.glieder = spf_lexer_starten(schöpfer, lexer, 0);
    }

    bis_sf_hinzufügen(speicher, dateien, neu);
    return bis_sf_letztes(dateien);
}

// Erstes Bezeichner-Glied mit dem Namen ab dem Anker
static w32
spf_verzeichnis_glied_suchen(
    SPF_verzeichnis_datei_t* datei,
    BIS_text_t name,
    SPF_spanne_t anker,
    g32* von,
    g32* bis)
{
    if (datei == NULL || !datei->lesbar)
    {
        return false;
    }

    g32 anzahl = bis_feld_anzahl(datei->glieder);
    g32 links = 0;
    g32 rechts = anzahl;
    while (links < rechts)
    {
        g32 mitte = links + (rechts - links) / 2;
        SPF_glied_t* g = bis_feld_zgr_element(datei->glieder, mitte);
        if (g->spanne.von.versatz < anker.von.versatz)
        {
            links = mitte + 1;
        }
        else
        {
            rechts = mitte;
        }
    }

    for (g32 i = links; i < anzahl && i < links + SPF_VERZEICHNIS_SUCHWEITE; ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(datei->glieder, i);
        if (g->art == SPF_GLIED_BEZEICHNER && !g->spanne.von.erzeugt && bis_text_ist_gleich(g->text, name))
        {
            *bis = g->spanne.bis.versatz;
            *von = *bis - (g32)name.größe; // ohne das `@` eines geschützten Namens
            return true;
        }
    }

    return false;
}

static int
spf_verzeichnis_text_vergleichen(BIS_text_t a, BIS_text_t b)
{
    g64 gemeinsam = a.größe < b.größe ? a.größe : b.größe;
    int erg = gemeinsam > 0 ? memcmp(a.daten, b.daten, (size_t)gemeinsam) : 0;
    if (erg != 0)
    {
        return erg;
    }
    return (a.größe > b.größe) - (a.größe < b.größe);
}

static int
spf_verzeichnis_stellen_vergleichen(const void* a, const void* b)
{
    const SPF_name_stelle_t* links = a;
    const SPF_name_stelle_t* rechts = b;

    int erg = spf_verzeichnis_text_vergleichen(links->datei, rechts->datei);
    if (erg != 0)
    {
        return erg;
    }
    if (links->von != rechts->von)
    {
        return links->von < rechts->von ? -1 : 1;
    }
    // Zu einer Stelle zuerst die genaueste Meldung, unter gleich genauen die frühere Deklaration
    if (links->art != rechts->art)
    {
        return links->art > rechts->art ? -1 : 1;
    }
    erg = spf_verzeichnis_text_vergleichen(links->dekl_datei, rechts->dekl_datei);
    if (erg != 0)
    {
        return erg;
    }
    return (links->dekl_von > rechts->dekl_von) - (links->dekl_von < rechts->dekl_von);
}

// Binäre Suche nach der Stelle, die genau bei (datei, von) beginnt
static SPF_name_stelle_t*
spf_verzeichnis_stelle_ab(const SPF_verzeichnis_t* verzeichnis, BIS_text_t datei, g32 von)
{
    n64 links = 0;
    n64 rechts = bis_sf_anzahl(&verzeichnis->stellen);
    while (links < rechts)
    {
        n64 mitte = links + (rechts - links) / 2;
        SPF_name_stelle_t* s = bis_sf_element(&verzeichnis->stellen, mitte);
        int erg = spf_verzeichnis_text_vergleichen(s->datei, datei);
        if (erg == 0)
        {
            erg = (s->von > von) - (s->von < von);
        }
        if (erg == 0)
        {
            return s;
        }
        if (erg < 0)
        {
            links = mitte + 1;
        }
        else
        {
            rechts = mitte;
        }
    }
    return NULL;
}

void
spf_verzeichnis_abschließen(
    SPF_verzeichnis_t* verzeichnis,
    SPF_schöpfer_t* schöpfer,
    BIS_text_t haupt_datei,
    BIS_text_t haupt_inhalt)
{
    if (verzeichnis == NULL || schöpfer == NULL)
    {
        return;
    }

    bis_sf_leeren(&verzeichnis->stellen);

    n64 anzahl = bis_sf_anzahl(&verzeichnis->meldungen);
    if (anzahl == 0)
    {
        return;
    }

    BIS_speicher_t* speicher = verzeichnis->speicher;
    SPF_name_stelle_t* stellen = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(SPF_name_stelle_t));
    if (stellen == NULL)
    {
        return;
    }

    SPF_verzeichnis_dateien_t dateien;
    bis_sf_init(&dateien);
    spf_verzeichnis_datei(verzeichnis, schöpfer, &dateien, haupt_datei, &haupt_inhalt);

    n64 gefunden = 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_name_meldung_t* m = bis_sf_element(&verzeichnis->meldungen, i);
        SPF_name_stelle_t stelle = {
            .name = m->name,
            .datei = spf_stelle_datei(&m->anker.von),
            .art = m->art,
            .datentyp = m->datentyp,
        };

        SPF_verzeichnis_datei_t* datei = spf_verzeichnis_datei(verzeichnis, schöpfer, &dateien, stelle.datei, NULL);
        if (!spf_verzeichnis_glied_suchen(datei, m->name, m->anker, &stelle.von, &stelle.bis))
        {
            continue;
        }

        if (spf_stelle_datei(&m->dekl_anker.von).daten != NULL)
        {
            SPF_verzeichnis_datei_t* ziel = spf_verzeichnis_datei(
                verzeichnis, schöpfer, &dateien, spf_stelle_datei(&m->dekl_anker.von), NULL);
            // Ohne auffindbare Deklaration (Vorspann) gilt der Name als eingebaut
            if (spf_verzeichnis_glied_suchen(ziel, m->name, m->dekl_anker, &stelle.dekl_von, &stelle.dekl_bis))
            {
                stelle.dekl_datei = spf_stelle_datei(&m->dekl_anker.von);
                stelle.ist_deklaration = stelle.von == stelle.dekl_von &&
                    spf_verzeichnis_pfade_gleich(stelle.datei, stelle.dekl_datei);
            }
        }

        if (spf_stelle_datei(&m->gruppe_anker.von).daten != NULL)
        {
            SPF_verzeichnis_datei_t* gruppe = spf_verzeichnis_datei(
                verzeichnis, schöpfer, &dateien, spf_stelle_datei(&m->gruppe_anker.von), NULL);
            g32 bis = 0;
            if (spf_verzeichnis_glied_suchen(gruppe, m->name, m->gruppe_anker, &stelle.gruppe_von, &bis))
            {
                stelle.gruppe_datei = spf_stelle_datei(&m->gruppe_anker.von);
            }
        }

        stellen[gefunden++] = stelle;
    }

    qsort(stellen, (size_t)gefunden, sizeof(SPF_name_stelle_t), spf_verzeichnis_stellen_vergleichen);

    for (n64 i = 0; i < gefunden; ++i)
    {
        SPF_name_stelle_t* vorige = bis_sf_letztes(&verzeichnis->stellen);
        if (vorige != NULL && vorige->von == stellen[i].von &&
            spf_verzeichnis_text_vergleichen(vorige->datei, stellen[i].datei) == 0)
        {
            if (vorige->datentyp == NULL)
            {
                vorige->datentyp = stellen[i].datentyp;
            }
            if (vorige->gruppe_datei.daten == NULL)
            {
                vorige->gruppe_datei = stellen[i].gruppe_datei;
                vorige->gruppe_von = stellen[i].gruppe_von;
            }
            continue;
        }
        bis_sf_hinzufügen(speicher, &verzeichnis->stellen, stellen[i]);
    }

    // Verwendungen übernehmen die Art ihrer Deklaration (»Feld« statt »Variable«)
    n64 eindeutig = bis_sf_anzahl(&verzeichnis->stellen);
    for (n64 i = 0; i < eindeutig; ++i)
    {
        SPF_name_stelle_t* stelle = bis_sf_element(&verzeichnis->stellen, i);
        if (stelle->ist_deklaration || stelle->dekl_datei.daten == NULL)
        {
            continue;
        }
        SPF_name_stelle_t* dekl = spf_verzeichnis_stelle_ab(verzeichnis, stelle->dekl_datei, stelle->dekl_von);
        if (dekl == NULL || !dekl->ist_deklaration)
        {
            continue;
        }
        if (dekl->datentyp == NULL)
        {
            dekl->datentyp = stelle->datentyp;
        }
        if (stelle->datentyp == NULL)
        {
            stelle->datentyp = dekl->datentyp;
        }
        if (dekl->art > stelle->art)
        {
            stelle->art = dekl->art;
        }
        stelle->gruppe_datei = dekl->gruppe_datei;
        stelle->gruppe_von = dekl->gruppe_von;
    }
}

const SPF_name_stelle_t*
spf_verzeichnis_stelle_bei(
    const SPF_verzeichnis_t* verzeichnis,
    BIS_text_t datei,
    g32 byte)
{
    if (verzeichnis == NULL)
    {
        return NULL;
    }

    const SPF_name_stelle_t* dahinter = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&verzeichnis->stellen, i);
        if (byte < s->von || byte > s->bis || !spf_verzeichnis_pfade_gleich(s->datei, datei))
        {
            continue;
        }
        if (byte < s->bis)
        {
            return s;
        }
        dahinter = s; // Cursor unmittelbar hinter dem Namen
    }

    return dahinter;
}

const char*
spf_name_art_bezeichnung(g32 art)
{
    switch (art)
    {
        case SPF_NAME_VARIABLE:      return "variable";
        case SPF_NAME_KONSTANTE:     return "konstante";
        case SPF_NAME_ROUTINE:       return "routine";
        case SPF_NAME_TYP:           return "typ";
        case SPF_NAME_MODUL:         return "modul";
        case SPF_NAME_BIBLIOTHEK:    return "bibliothek";
        case SPF_NAME_PARAMETER:     return "parameter";
        case SPF_NAME_TYPPARAMETER:  return "typparameter";
        case SPF_NAME_FELD:          return "feld";
        case SPF_NAME_VARIANTENFALL: return "variantenfall";
        case SPF_NAME_METHODE:       return "methode";
        case SPF_NAME_MARKE:         return "sprungmarke";
        default:                     return "symbol";
    }
}
