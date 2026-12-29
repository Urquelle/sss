#include "spf/einfügung.h"

#include "spf/erweiterung.h"
#include "spf/lexer.h"
#include "spf/quelle.h"

#include <stdio.h>
#include <string.h>

// Daran erkennt der Ersteller seine Dateien wieder
#define EINF_KOPF "## Erzeugt von #einfügen in "

static BIS_text_t
einf_text(SPF_schöpfer_t* schöpfer, const char* daten, g64 größe)
{
    char* kopie = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, größe + 1);
    memcpy(kopie, daten, (size_t)größe);
    kopie[größe] = '\0';
    BIS_text_t erg = { .daten = kopie, .größe = größe };
    erg.länge = bis_text_länge(erg);
    return erg;
}

// `d/haupt.sss` und `<haupt.sss>` ergeben `haupt`
static BIS_text_t
einf_stamm(BIS_text_t pfad)
{
    BIS_text_t erg = bis_bs_pfad_dateiname(pfad);
    if (erg.größe > 1 && erg.daten[0] == '<' && erg.daten[erg.größe - 1] == '>')
    {
        erg.daten += 1;
        erg.größe -= 2;
    }
    if (erg.größe > 4 && memcmp(erg.daten + erg.größe - 4, ".sss", 4) == 0)
    {
        erg.größe -= 4;
    }
    return erg;
}

// Der Ordner `.sss/<haupt>` neben dem Hauptprogramm. Je Hauptprogramm einer: Beim Aufräumen des einen darf nichts
// vom anderen verschwinden
static w32
einf_ordner(const SPF_schöpfer_t* schöpfer, char* außen, char* innen, size_t platz)
{
    BIS_text_t haupt = schöpfer->einfügen_haupt;
    BIS_text_t neben = bis_bs_pfad_verzeichnis(haupt);
    BIS_text_t stamm = einf_stamm(haupt);
    w32 trenner = neben.größe > 0 && !bis_bs_pfad_ist_trenner(neben.daten[neben.größe - 1]);
    int n = snprintf(außen, platz, "%.*s%s.sss", (int)neben.größe, neben.größe > 0 ? neben.daten : "", trenner ? "/" : "");
    int m = snprintf(innen, platz, "%s/%.*s", außen, (int)stamm.größe, stamm.daten);
    return stamm.größe > 0 && n > 0 && (size_t)n < platz && m > 0 && (size_t)m < platz;
}

// Der Name ist in jedem Bau derselbe: Quelle, Zeile und Spalte, dazu die Ausprägung. Ergibt dieselbe Stelle
// verschiedene Texte (ein Modul mit verschiedenen Parametern) oder heißen zwei Quellen gleich, folgt eine Nummer
static BIS_text_t
einf_benennen(
    SPF_schöpfer_t* schöpfer, const SPF_stelle_t* stelle, BIS_text_t ausprägung, BIS_text_t inhalt)
{
    char außen[2048];
    char innen[2048];
    w32 als_datei = schöpfer->einfügen_haupt.größe > 0 && einf_ordner(schöpfer, außen, innen, sizeof(innen));
    BIS_text_t stamm = einf_stamm(stelle->quelldatei);
    SPF_quelle_position_t ort = spf_quelle_position_aus_text(stelle->text, stelle->versatz);

    for (g32 nummer = 1;; ++nummer)
    {
        char zusatz[16] = "";
        if (nummer > 1)
        {
            snprintf(zusatz, sizeof(zusatz), "_%d", nummer);
        }
        char puffer[4096];
        int n = snprintf(puffer, sizeof(puffer), "%s%s%.*s_%d_%d%s%.*s%s%s",
            als_datei ? innen : "<", als_datei ? "/" : "", (int)stamm.größe, stamm.daten, ort.zeile, ort.spalte_utf8,
            ausprägung.größe > 0 ? "_" : "", (int)ausprägung.größe, ausprägung.größe > 0 ? ausprägung.daten : "",
            zusatz, als_datei ? ".sss" : ">");
        n = n < (int)sizeof(puffer) ? n : (int)sizeof(puffer) - 1;
        BIS_text_t name = { .daten = puffer, .größe = n };

        w32 belegt = false;
        for (n64 i = 0; i < bis_sf_anzahl(&schöpfer->eingefügte); ++i)
        {
            const SPF_eingefügter_text_t* e = bis_sf_element(&schöpfer->eingefügte, i);
            if (!bis_text_ist_gleich(e->name, name))
            {
                continue;
            }
            // Teilprogramme lesen Module noch einmal ein: dieselbe Stelle, derselbe Text
            if (e->versatz == stelle->versatz && bis_text_ist_gleich(e->ursprung, stelle->quelldatei) &&
                bis_text_ist_gleich(e->inhalt, inhalt))
            {
                return e->name;
            }
            belegt = true;
        }
        if (!belegt)
        {
            SPF_eingefügter_text_t neu = {
                .name = einf_text(schöpfer, puffer, n),
                .inhalt = inhalt,
                .ursprung = stelle->quelldatei,
                .versatz = stelle->versatz,
            };
            bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->eingefügte, neu);
            return neu.name;
        }
    }
}

// »haupt.sss:3 → haupt_3_1.sss:2 → …«, von außen nach innen; aus einer langen Kette nur Anfang und Ende
static void
einf_kette_beschreiben(const SPF_spanne_t* innen, char* ziel, size_t platz)
{
    const SPF_spanne_t* glieder[SPF_EINFÜGEN_MAX_TIEFE + 2];
    g32 anzahl = 0;
    for (const SPF_spanne_t* s = innen; s != NULL && anzahl < SPF_EINFÜGEN_MAX_TIEFE + 2; s = s->von.eingefügt)
    {
        glieder[anzahl++] = s;
    }
    size_t länge = 0;
    ziel[0] = '\0';
    for (g32 i = anzahl - 1; i >= 0 && länge + 1 < platz; --i)
    {
        if (anzahl > 6 && i < anzahl - 3 && i > 1)
        {
            continue;
        }
        BIS_text_t datei = bis_bs_pfad_dateiname(glieder[i]->von.quelldatei);
        g32 zeile = spf_quelle_position_aus_text(glieder[i]->von.text, glieder[i]->von.versatz).zeile;
        int n = snprintf(ziel + länge, platz - länge, "%s%s%.*s:%d", i < anzahl - 1 ? " → " : "",
            anzahl > 6 && i == 1 ? "… → " : "", (int)datei.größe, datei.daten, zeile);
        länge += n > 0 ? (size_t)n : 0;
    }
}

SPF_syntax_t*
spf_einfügung_vorbereiten(
    SPF_schöpfer_t* schöpfer, SYN_knoten_t* knoten, BIS_text_t text, BIS_text_t ausprägung, SPF_diagnostik_t* diagnostik)
{
    BIS_speicher_t* sp = schöpfer->pspeicher;
    g32 tiefe = 0;
    for (const SPF_spanne_t* s = knoten->spanne.von.eingefügt; s != NULL; s = s->von.eingefügt)
    {
        tiefe += 1;
    }
    if (tiefe >= SPF_EINFÜGEN_MAX_TIEFE)
    {
        char kette[1024];
        einf_kette_beschreiben(&knoten->spanne, kette, sizeof(kette));
        char meldung[1200];
        int n = snprintf(meldung, sizeof(meldung), "#einfügen ist zu tief verschachtelt (höchstens %d Ebenen): %s.",
            SPF_EINFÜGEN_MAX_TIEFE, kette);
        n = n < (int)sizeof(meldung) ? n : (int)sizeof(meldung) - 1;
        spf_diagnostik_melden_fehler(sp, diagnostik, knoten->spanne,
            spf_fehler(sp, einf_text(schöpfer, meldung, n), SPF_FEHLER_KENNUNG_BEDINGT_FEHLER));
        return NULL;
    }

    const SPF_stelle_t* stelle = &knoten->spanne.von;
    BIS_text_t stamm = bis_bs_pfad_dateiname(stelle->quelldatei);
    static const char* const format = EINF_KOPF "%.*s, Zeile %d. Der nächste Bau überschreibt Änderungen.\n%.*s%s";
    g64 platz = (g64)strlen(format) + stamm.größe + text.größe + 32;
    char* daten = sp->Anfordern(sp, platz);
    int n = snprintf(daten, (size_t)platz, format, (int)stamm.größe, stamm.daten,
        spf_quelle_position_aus_text(stelle->text, stelle->versatz).zeile, (int)text.größe,
        text.größe > 0 ? text.daten : "", text.größe > 0 && text.daten[text.größe - 1] == '\n' ? "" : "\n");
    BIS_text_t inhalt = { .daten = daten, .größe = n };
    inhalt.länge = bis_text_länge(inhalt);

    BIS_text_t name = einf_benennen(schöpfer, stelle, ausprägung, inhalt);
    SPF_lexer_t* lexer = spf_lexer(sp, name, inhalt);
    spf_erweiterungen_übernehmen(schöpfer, lexer, stelle->quelldatei, stelle->versatz);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    SPF_spanne_t* ursprung = sp->Anfordern(sp, sizeof(SPF_spanne_t));
    *ursprung = knoten->spanne;
    for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        g->spanne.von.eingefügt = ursprung;
    }
    for (g32 i = 0; i < bis_feld_anzahl(lexer->diagnostik.meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(lexer->diagnostik.meldungen, i);
        m->spanne.von.eingefügt = ursprung;
    }

    SPF_syntax_t* erg = spf_syntax(schöpfer, name, glieder);
    spf_diagnostik_übernehmen(sp, diagnostik, &lexer->diagnostik);
    SPF_einfügung_t* e = knoten->anweisung->bedingt.einfügung;
    e->knoten = knoten;
    e->syntax = erg;
    erg->einfügung = e;
    erg->geladene = knoten->herkunft->geladene;
    return erg;
}

// --- Ablage --------------------------------------------------------------------------------------

typedef struct EINF_aufräumen_t
{
    SPF_schöpfer_t* schöpfer;
    const char* ordner;
    BIS_SegmentFeld(BIS_text_t) überzählige;
} EINF_aufräumen_t;

static void
einf_datei_prüfen(const char* name, w32 ist_verzeichnis, void* kontext)
{
    EINF_aufräumen_t* a = kontext;
    SPF_schöpfer_t* sch = a->schöpfer;
    size_t länge = strlen(name);
    if (ist_verzeichnis || länge < 5 || strcmp(name + länge - 4, ".sss") != 0)
    {
        return;
    }
    char pfad[4096];
    int n = snprintf(pfad, sizeof(pfad), "%s/%s", a->ordner, name);
    if (n <= 0 || n >= (int)sizeof(pfad))
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&sch->eingefügte); ++i)
    {
        const SPF_eingefügter_text_t* e = bis_sf_element(&sch->eingefügte, i);
        if (bis_text_ist_gleich(e->name, bis_text(pfad)))
        {
            return;
        }
    }
    BIS_datei_t datei = {0};
    g64 kopf = (g64)strlen(EINF_KOPF);
    if (sch->bs.DateiEinlesen(bis_text(pfad), &datei))
    {
        if (datei.inhalt.größe > kopf && memcmp(datei.inhalt.daten, EINF_KOPF, (size_t)kopf) == 0)
        {
            bis_sf_hinzufügen(sch->pspeicher, &a->überzählige, einf_text(sch, pfad, n));
        }
        bis_bs_datei_freigeben(&sch->bs, &datei);
    }
}

void
spf_einfügungen_ablegen(SPF_schöpfer_t* schöpfer, w32 aufräumen, SPF_diagnostik_t* diagnostik)
{
    char außen[2048];
    char innen[2048];
    if (schöpfer->einfügen_haupt.größe <= 0 || !einf_ordner(schöpfer, außen, innen, sizeof(innen)))
    {
        return;
    }
    n64 anzahl = bis_sf_anzahl(&schöpfer->eingefügte);
    w32 schreibbar = anzahl == 0 || (bis_bs_verzeichnis_anlegen(außen) && bis_bs_verzeichnis_anlegen(innen));
    for (n64 i = 0; i < anzahl && schreibbar; ++i)
    {
        const SPF_eingefügter_text_t* e = bis_sf_element(&schöpfer->eingefügte, i);
        BIS_datei_t datei = {0};
        w32 gleich = false;
        if (schöpfer->bs.DateiEinlesen(e->name, &datei))
        {
            gleich = bis_text_ist_gleich(datei.inhalt, e->inhalt);
            bis_bs_datei_freigeben(&schöpfer->bs, &datei);
        }
        schreibbar = gleich || bis_bs_datei_schreiben(&schöpfer->bs, e->name, e->inhalt);
    }
    if (!schreibbar)
    {
        char meldung[2300];
        int n = snprintf(meldung, sizeof(meldung),
            "Der von #einfügen erzeugte Code lässt sich nicht in »%s« ablegen; Meldungen zeigen ihn trotzdem.", innen);
        spf_diagnostik_melden_warnung(schöpfer->pspeicher, diagnostik, spf_spanne(),
            einf_text(schöpfer, meldung, n), SPF_FEHLER_KENNUNG_BEDINGT_FEHLER);
        return;
    }

    if (!aufräumen)
    {
        return;
    }
    EINF_aufräumen_t a = { .schöpfer = schöpfer, .ordner = innen };
    bis_sf_init(&a.überzählige);
    if (!bis_bs_verzeichnis_auflisten(innen, einf_datei_prüfen, &a))
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&a.überzählige); ++i)
    {
        BIS_text_t pfad = bis_sf_wert(&a.überzählige, i);
        bis_bs_datei_löschen(&schöpfer->bs, pfad);
    }
    if (bis_sf_anzahl(&a.überzählige) > 0)
    {
        // Beide nur, wenn sie jetzt leer sind
        bis_bs_verzeichnis_löschen(innen);
        bis_bs_verzeichnis_löschen(außen);
    }
}
