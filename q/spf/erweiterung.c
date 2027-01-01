#include "spf/erweiterung.h"

#include "spf/asb.h"
#include "spf/asb_kinder.h"
#include "spf/bedingt.h"
#include "spf/diagnostik.h"
#include "spf/ir.h"
#include "spf/ir_streng.h"
#include "spf/opt.h"
#include "spf/lexer.h"
#include "spf/quelle.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"
#include "spf/syntax.h"
#include "spf/zeichen.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define SPF_ERWEITERUNG_NAME_MAX 64

static BIS_text_t sem_typ_kurzname(BIS_speicher_t* speicher, SEM_datentyp_t* dt);
static void sem_überladung_argument_vorab(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* arg);

// Was sie falsch angemeldet hat
typedef enum ERW_anmeldung_e
{
    ERW_ANMELDUNG_GUT = 0,
    ERW_ANMELDUNG_AUSLÖSER,
    ERW_ANMELDUNG_EINGRIFF,
    ERW_ANMELDUNG_BACKEND,
    ERW_ANMELDUNG_DURCHLAUF,
    ERW_ANMELDUNG_FRONTEND,
} ERW_anmeldung_e;

static ERW_anmeldung_e erw_anmelden_lassen(SPF_erweiterungen_t* e, SPF_erweiterung_t* erweiterung);
static BIS_text_t erw_doppelbelegung(const SPF_erweiterung_t* a, const SPF_erweiterung_t* b);

static BIS_text_t
erw_text_kopieren(BIS_speicher_t* speicher, const char* daten, g64 größe)
{
    char* kopie = speicher->Anfordern(speicher, größe + 1);
    if (größe > 0)
    {
        memcpy(kopie, daten, (size_t)größe);
    }
    kopie[größe] = '\0';
    return bis_text(kopie);
}

const SPF_erweiterung_rückruf_t spf_erweiterung_rückrufe[] = {
    { "erweiterung_version", "N32", { NULL } },
    { "erweiterung_anmelden", NULL, { "*Erstellertabelle", "*Lauf" } },
    { "erweiterung_lexen", "G64", { "*Erstellertabelle", "*Lauf", "N32", "*CText" } },
    { "erweiterung_lesen", "Option[*Knoten]", { "*Erstellertabelle", "*Lauf", "N32", "Option[*Knoten]" } },
    { "erweiterung_ersetzen", "Option[*Knoten]", { "*Erstellertabelle", "*Lauf", "Option[*Knoten]" } },
    { "erweiterung_eingreifen", "Option[*Knoten]",
        { "*Erstellertabelle", "*Lauf", "N32", "N32", "Option[*Knoten]" } },
    { "erweiterung_datei", NULL, { "*Erstellertabelle", "*Lauf", "Option[*Knoten]" } },
    { "erweiterung_backend", NULL, { "*Erstellertabelle", "*Lauf" } },
    { "erweiterung_durchlauf", NULL, { "*Erstellertabelle", "*Lauf", "N32" } },
    { "erweiterung_editor", NULL, { "*Erstellertabelle", "*Lauf", "N32", "G64", "Option[*Knoten]" } },
    { NULL, NULL, { NULL } },
};

const SPF_erweiterung_rückruf_t*
spf_erweiterung_rückruf(BIS_text_t name)
{
    for (const SPF_erweiterung_rückruf_t* r = spf_erweiterung_rückrufe; r->name != NULL; ++r)
    {
        if (bis_text_ist_gleich(name, bis_text((char*)r->name)))
        {
            return r;
        }
    }
    return NULL;
}

// --- Laden ---------------------------------------------------------------------------------------

SPF_erweiterungen_t*
spf_erweiterungen_erstellen(BIS_speicher_t* speicher)
{
    return speicher->Anfordern(speicher, sizeof(SPF_erweiterungen_t));
}

void
spf_erweiterungen_init(SPF_erweiterungen_t* e, BIS_betriebssystem_t bs)
{
    *e = (SPF_erweiterungen_t){ .bs = bs, .speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0) };
    bis_bs_sperre_init(&e->sperre);
    bis_bs_sperre_init(&e->lauf_sperre);
    bis_sf_init(&e->ordner);
    bis_sf_init(&e->geladene);
}

void
spf_erweiterungen_freigeben(SPF_erweiterungen_t* e)
{
    if (e == NULL)
    {
        return;
    }
    bis_bs_sperre_zerstören(&e->lauf_sperre);
    bis_bs_sperre_zerstören(&e->sperre);
    bis_speicher_arena_zerstören(&e->speicher);
}

void
spf_erweiterungen_ordner_hinzufügen(SPF_erweiterungen_t* e, BIS_text_t ordner)
{
    // Vollständig, damit beim Laden weder das Arbeitsverzeichnis noch PATH mitreden
    char voll[8192];
    int n;
    char arbeit[4096];
    if (bis_bs_pfad_ist_absolut(ordner))
    {
        n = snprintf(voll, sizeof(voll), "%.*s", (int)ordner.größe, ordner.daten);
    }
    else if (bis_bs_arbeitsverzeichnis(arbeit, (g64)sizeof(arbeit)))
    {
        n = snprintf(voll, sizeof(voll), "%s/%.*s", arbeit, (int)ordner.größe, ordner.daten);
    }
    else
    {
        return;
    }
    char ziel[8192];
    g64 länge = 0;
    if (n <= 0 || n >= (int)sizeof(voll) ||
        !bis_bs_pfad_normalisieren(bis_text(voll), ziel, (g64)sizeof(ziel), &länge))
    {
        return;
    }
    bis_bs_sperre_sperren(&e->sperre);
    BIS_text_t kopie = erw_text_kopieren(&e->speicher, ziel, länge);
    bis_sf_hinzufügen(&e->speicher, &e->ordner, kopie);
    bis_bs_sperre_entsperren(&e->sperre);
}

void
spf_erweiterungen_standardordner_hinzufügen(SPF_erweiterungen_t* e)
{
    char ordner[4096];
    if (bis_bs_erweiterungen_verzeichnis(ordner, (g64)sizeof(ordner)))
    {
        spf_erweiterungen_ordner_hinzufügen(e, bis_text(ordner));
    }
    char programm[4096];
    if (bis_bs_programm_verzeichnis(programm, (g64)sizeof(programm)))
    {
        char daneben[4200];
        snprintf(daneben, sizeof(daneben), "%s/erweiterungen", programm);
        spf_erweiterungen_ordner_hinzufügen(e, bis_text(daneben));
    }
}

SPF_datei_erweiterungen_t*
spf_datei_erweiterungen(BIS_speicher_t* speicher)
{
    SPF_datei_erweiterungen_t* erg = speicher->Anfordern(speicher, sizeof(SPF_datei_erweiterungen_t));
    *erg = (SPF_datei_erweiterungen_t){0};
    bis_sf_init(&erg->liste);
    return erg;
}

// Nur ein Name: Ein Pfad könnte auf eine Bibliothek im Projekt zeigen
static w32
erw_name_erlaubt(BIS_text_t name)
{
    if (name.größe <= 0 || name.größe > SPF_ERWEITERUNG_NAME_MAX)
    {
        return false;
    }
    for (g64 i = 0; i < name.größe; ++i)
    {
        unsigned char z = (unsigned char)name.daten[i];
        w32 gut = (z >= 'a' && z <= 'z') || (z >= 'A' && z <= 'Z') || (z >= '0' && z <= '9') || z == '_' || z == '-'
            || z >= 0x80;
        if (!gut)
        {
            return false;
        }
    }
    return true;
}

// Unter `e->sperre`
static SPF_erweiterung_t*
erw_laden(SPF_erweiterungen_t* e, BIS_speicher_t* speicher, BIS_text_t name, const char* pfad, BIS_text_t* meldung)
{
    void* bibliothek = bis_bs_bibliothek_laden_genau(pfad);
    if (bibliothek == NULL)
    {
        *meldung = spf_diagnostik_formatieren(speicher,
            "Die Erweiterung »%s« lässt sich nicht laden: %s ist keine Bibliothek für diesen Rechner, oder ihr fehlt "
            "eine andere.", name.daten, pfad);
        return NULL;
    }
    uint32_t (*Version)(void);
    SPF_erweiterung_t neu = { .name = erw_text_kopieren(&e->speicher, name.daten, name.größe) };
    *(void**)&Version = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_version");
    *(void**)&neu.Anmelden = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_anmelden");
    *(void**)&neu.Lexen = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_lexen");
    *(void**)&neu.Lesen = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_lesen");
    *(void**)&neu.Ersetzen = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_ersetzen");
    *(void**)&neu.Eingreifen = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_eingreifen");
    *(void**)&neu.Datei = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_datei");
    *(void**)&neu.Übersetzen = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_backend");
    *(void**)&neu.Durchlaufen = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_durchlauf");
    *(void**)&neu.Editor = bis_bs_bibliothek_symbol(bibliothek, "erweiterung_editor");
    if (Version == NULL || (neu.Datei == NULL && neu.Anmelden == NULL))
    {
        *meldung = spf_diagnostik_formatieren(speicher,
            "%s ist keine Erweiterung: Sie exportiert %s nicht.", pfad,
            Version == NULL ? "»erweiterung_version«" : "weder »erweiterung_datei« noch »erweiterung_anmelden«");
        bis_bs_bibliothek_schließen(bibliothek);
        return NULL;
    }
    uint32_t version = Version();
    if (version < 1 || version > SSS_ERWEITERUNG_VERSION)
    {
        *meldung = spf_diagnostik_formatieren(speicher,
            "Die Erweiterung »%s« ist für Version %u der Schnittstelle gebaut, dieser Ersteller kennt %s%d.", name.daten,
            (unsigned)version, SSS_ERWEITERUNG_VERSION > 1 ? "1 bis " : "nur ", SSS_ERWEITERUNG_VERSION);
        bis_bs_bibliothek_schließen(bibliothek);
        return NULL;
    }

    SPF_erweiterung_t* erg = e->speicher.Anfordern(&e->speicher, sizeof(SPF_erweiterung_t));
    *erg = neu;
    bis_sf_init(&erg->auslöser);
    bis_sf_init(&erg->operatoren);
    bis_sf_init(&erg->eingriffe);
    bis_sf_init(&erg->namen);
    ERW_anmeldung_e falsch = erw_anmelden_lassen(e, erg);
    switch (falsch)
    {
        case ERW_ANMELDUNG_GUT: break;
        case ERW_ANMELDUNG_AUSLÖSER:
            *meldung = spf_diagnostik_formatieren(speicher,
                "Die Erweiterung »%s« meldet einen Auslöser an, der nicht geht: Er braucht eine Nummer über 0, einen Text von "
                "1 bis %d Bytes ohne Leerzeichen am Anfang und »erweiterung_lexen« oder »erweiterung_lesen«; die Stärke eines "
                "Operators liegt zwischen 1 und 89.", name.daten, SPF_ERWEITERUNG_NAME_MAX);
            break;
        case ERW_ANMELDUNG_EINGRIFF:
            *meldung = spf_diagnostik_formatieren(speicher,
                "Die Erweiterung »%s« meldet einen Eingriff an, der nicht geht: Er braucht einen Zeitpunkt, eine Art von "
                "Knoten, die Eingriffe erlaubt, oder einen Fehler, und »erweiterung_eingreifen«.", name.daten);
            break;
        case ERW_ANMELDUNG_BACKEND:
            *meldung = spf_diagnostik_formatieren(speicher,
                "Die Erweiterung »%s« meldet ein Backend an, das nicht geht: Es braucht »erweiterung_backend«, eine Angabe, was "
                "es liefert, und Nummern aus der Kopfdatei für das, was es kann.", name.daten);
            break;
        case ERW_ANMELDUNG_DURCHLAUF:
            *meldung = spf_diagnostik_formatieren(speicher,
                "Die Erweiterung »%s« meldet einen Durchlauf an, der nicht geht: Er braucht »erweiterung_durchlauf« und als "
                "Zeitpunkt SSS_VOR_OPTIMIERUNG oder SSS_NACH_OPTIMIERUNG.", name.daten);
            break;
        case ERW_ANMELDUNG_FRONTEND:
            *meldung = spf_diagnostik_formatieren(speicher,
                "Die Erweiterung »%s« meldet ein Frontend an, das nicht geht: Es braucht genau eine Nummer über 0 und "
                "»erweiterung_lexen« oder »erweiterung_lesen«.", name.daten);
            break;
    }
    if (falsch != ERW_ANMELDUNG_GUT)
    {
        bis_bs_bibliothek_schließen(bibliothek);
        return NULL;
    }
    bis_sf_hinzufügen(&e->speicher, &e->geladene, erg);
    return erg;
}

// Was fehlt, wird nicht gemerkt: Im Editor soll eine eben eingerichtete Erweiterung ohne Neustart gelten
static SPF_erweiterung_t*
erw_bereitstellen(SPF_erweiterungen_t* e, BIS_speicher_t* speicher, BIS_text_t name, BIS_text_t* meldung)
{
    for (n64 i = 0; i < bis_sf_anzahl(&e->geladene); ++i)
    {
        if (bis_text_ist_gleich(bis_sf_wert(&e->geladene, i)->name, name))
        {
            return bis_sf_wert(&e->geladene, i);
        }
    }
    BIS_text_t gesucht = bis_text("");
    for (n64 i = 0; i < bis_sf_anzahl(&e->ordner); ++i)
    {
        BIS_text_t ordner = bis_sf_wert(&e->ordner, i);
        BIS_text_t pfad = spf_diagnostik_formatieren(speicher, "%s/%s" SPF_ERWEITERUNG_ENDUNG, ordner.daten, name.daten);
        if (bis_bs_datei_existiert(&e->bs, pfad))
        {
            return erw_laden(e, speicher, name, pfad.daten, meldung);
        }
        gesucht = spf_diagnostik_formatieren(speicher, "%s%s%s", gesucht.daten, i > 0 ? ", " : "", ordner.daten);
    }
    *meldung = spf_diagnostik_formatieren(speicher,
        "Die Erweiterung »%s« ist nicht eingerichtet. Gesucht wurde %s" SPF_ERWEITERUNG_ENDUNG " in: %s.",
        name.daten, name.daten, gesucht.daten);
    return NULL;
}

// `frontend`: Sie soll die ganze Datei lesen
static BIS_text_t
erw_einschalten(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_text_t name, w32 frontend)
{
    BIS_speicher_t* sp = schöpfer->pspeicher;
    SPF_erweiterungen_t* e = schöpfer->erweiterungen;
    BIS_text_t meldung = bis_text("");
    SPF_erweiterung_t* geladen = NULL;
    name = erw_text_kopieren(sp, name.daten, name.größe);
    if (!erw_name_erlaubt(name))
    {
        meldung = bis_text("#erweiterung erwartet den Namen einer Erweiterung aus Buchstaben, Ziffern, '_' und '-', "
            "keinen Pfad. Ihr Ordner wird mit --erweiterungen eingestellt.");
    }
    else if (schöpfer->ziel_web && e == NULL)
    {
        meldung = spf_diagnostik_formatieren(
            sp, "Diese Datei braucht die Erweiterung »%s«; im Erkunder gibt es keine.", name.daten);
    }
    else if (e == NULL || e->abgeschaltet)
    {
        meldung = spf_diagnostik_formatieren(
            sp, "Diese Datei braucht die Erweiterung »%s«, aber Erweiterungen sind abgeschaltet.", name.daten);
    }
    else
    {
        bis_bs_sperre_sperren(&e->sperre);
        geladen = erw_bereitstellen(e, sp, name, &meldung);
        bis_bs_sperre_entsperren(&e->sperre);
        if (frontend && geladen != NULL && geladen->frontend == 0)
        {
            meldung = spf_diagnostik_formatieren(sp, "Die Erweiterung »%s« hat kein Frontend.", name.daten);
            geladen = NULL;
        }
    }
    if (frontend && meldung.größe > 0)
    {
        meldung = spf_diagnostik_formatieren(
            sp, "Dateien mit der Endung ».%s« liest die Erweiterung gleichen Namens. %s", name.daten, meldung.daten);
    }

    for (n64 i = 0; geladen != NULL && i < bis_sf_anzahl(&lexer->aktive); ++i)
    {
        const SPF_erweiterung_t* andere = bis_sf_wert(&lexer->aktive, i)->erweiterung;
        if (andere == geladen)
        {
            return meldung; // dieselbe Zeile doppelt
        }
        BIS_text_t doppelt = erw_doppelbelegung(andere, geladen);
        if (doppelt.größe > 0)
        {
            meldung = spf_diagnostik_formatieren(sp,
                "Die Erweiterungen »%s« und »%s« wollen beide »%s« lesen und gehen darum nicht in einer Datei zusammen.",
                andere->name.daten, name.daten, doppelt.daten);
            geladen = NULL;
        }
    }

    SPF_datei_erweiterungen_t* dateien = schöpfer->datei_erweiterungen;
    SPF_datei_erweiterung_t neu = { .quelle = lexer->quelle, .erweiterung = geladen, .ab = lexer->index };
    bis_sf_init(&neu.bereiche);
    bis_sf_hinzufügen(sp, &dateien->liste, neu);
    dateien->fehlt = dateien->fehlt || geladen == NULL;
    if (geladen != NULL)
    {
        dateien->eingriffe = dateien->eingriffe || bis_sf_anzahl(&geladen->eingriffe) > 0;
        bis_sf_hinzufügen(sp, &lexer->aktive, bis_sf_letztes(&dateien->liste));
    }
    return meldung;
}

BIS_text_t
spf_erweiterung_einschalten(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_text_t name)
{
    return erw_einschalten(schöpfer, lexer, name, false);
}

void
spf_erweiterungen_datei_beginnen(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer)
{
    SPF_datei_erweiterungen_t* dateien = schöpfer->datei_erweiterungen;
    dateien->fehlt = false;
    for (n64 i = 0; i < bis_sf_anzahl(&dateien->liste); ++i)
    {
        SPF_datei_erweiterung_t* da = bis_sf_element(&dateien->liste, i);
        da->überholt = da->überholt || bis_text_ist_gleich(da->quelle, lexer->quelle);
        dateien->fehlt = dateien->fehlt || (!da->überholt && da->erweiterung == NULL);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&lexer->aktive); ++i)
    {
        SPF_datei_erweiterung_t* da = bis_sf_wert(&lexer->aktive, i);
        if (!bis_text_ist_gleich(da->quelle, lexer->quelle))
        {
            SPF_datei_erweiterung_t bruchstück = { .quelle = lexer->quelle, .erweiterung = da->erweiterung, .für = da };
            bis_sf_init(&bruchstück.bereiche);
            bis_sf_hinzufügen(schöpfer->pspeicher, &dateien->liste, bruchstück);
        }
    }
}

w32
spf_erweiterung_fehlt(const SPF_schöpfer_t* schöpfer, BIS_text_t quelle)
{
    SPF_datei_erweiterungen_t* dateien = schöpfer->datei_erweiterungen;
    for (n64 i = 0; dateien->fehlt && i < bis_sf_anzahl(&dateien->liste); ++i)
    {
        const SPF_datei_erweiterung_t* da = bis_sf_element(&dateien->liste, i);
        if (!da->überholt && da->erweiterung == NULL && bis_text_ist_gleich(da->quelle, quelle))
        {
            return true;
        }
    }
    return false;
}

static char
erw_klein(char z)
{
    return z >= 'A' && z <= 'Z' ? (char)(z - 'A' + 'a') : z;
}

BIS_text_t
spf_erweiterung_endung(BIS_speicher_t* speicher, BIS_text_t quelle)
{
    g64 punkt = quelle.größe - 1;
    while (punkt >= 0 && quelle.daten[punkt] != '.' && !bis_bs_pfad_ist_trenner(quelle.daten[punkt]))
    {
        punkt -= 1;
    }
    // `.name` ist eine versteckte Datei ohne Endung, `<name>` keine Datei
    if (punkt <= 0 || quelle.daten[punkt] != '.' || bis_bs_pfad_ist_trenner(quelle.daten[punkt - 1]) || quelle.daten[0] == '<')
    {
        return bis_text("");
    }
    BIS_text_t erg = erw_text_kopieren(speicher, quelle.daten + punkt + 1, quelle.größe - punkt - 1);
    for (g64 i = 0; i < erg.größe; ++i)
    {
        erg.daten[i] = erw_klein(erg.daten[i]);
    }
    return erw_name_erlaubt(erg) && !bis_text_ist_gleich(erg, bis_text("sss")) ? erg : bis_text("");
}

w32
spf_erweiterungen_lesen_datei(SPF_erweiterungen_t* e, BIS_text_t dateiname)
{
    if (e == NULL)
    {
        return false;
    }
    w32 erg = false;
    bis_bs_sperre_sperren(&e->sperre);
    for (n64 i = 0; !erg && i < bis_sf_anzahl(&e->geladene); ++i)
    {
        const SPF_erweiterung_t* da = bis_sf_wert(&e->geladene, i);
        g64 punkt = dateiname.größe - da->name.größe - 1;
        erg = da->frontend != 0 && punkt > 0 && dateiname.daten[punkt] == '.';
        for (g64 k = 0; erg && k < da->name.größe; ++k)
        {
            erg = erw_klein(dateiname.daten[punkt + 1 + k]) == da->name.daten[k];
        }
    }
    bis_bs_sperre_entsperren(&e->sperre);
    return erg;
}

// --- Syntaxbaum für Erweiterungen ----------------------------------------------------------------

struct SSS_knoten_t
{
    SYN_knoten_t* knoten; // NULL: die Datei
    SSS_knoten_t* eltern;
    SSS_knoten_t* kinder; // entstehen erst, wenn jemand danach fragt
    g64 anzahl;
    w32 gesammelt;
    SEM_datentyp_t* vorab; // erw_typ_vorab
    w32 vorab_geprüft;
};

typedef enum ERW_phase_e
{
    ERW_PHASE_DATEI = 0,
    ERW_PHASE_ANMELDEN,
    ERW_PHASE_LEXEN,
    ERW_PHASE_LESEN,
    ERW_PHASE_ERSETZEN,
    ERW_PHASE_EINGREIFEN,
    ERW_PHASE_BACKEND,
    ERW_PHASE_DURCHLAUF,
    ERW_PHASE_EDITOR,
} ERW_phase_e;

// Ein Aufruf einer Erweiterung. Was die Phase nicht hat, ist NULL
struct SSS_lauf_t
{
    ERW_phase_e phase;
    BIS_speicher_t* speicher; // für alles, was nur die Erweiterung sieht
    SPF_schöpfer_t* schöpfer;
    SEM_t* semantik;
    SPF_erweiterung_t* erweiterung;
    SPF_datei_erweiterung_t* von;
    SPF_diagnostik_t* diagnostik;
    SPF_spanne_t hier; // wo sie gerade arbeitet
    BIS_text_t quelle;
    BIS_text_t inhalt;
    SSS_knoten_t datei;
    w32 fehlerhaft; // sie hat Unzulässiges verlangt
    w32 eingriff_falsch;
    w32 backend_falsch;
    w32 durchlauf_falsch;
    w32 frontend_falsch;

    SPF_lexer_t* lexer;
    BIS_feld_t* glieder;
    g64 ab;       // ihr Text beginnt hier in der Datei
    g64 länge;
    g64 zuletzt;  // Ende des letzten Glieds, ab `ab`

    SPF_syntax_t* syntax;
    SPF_glied_t* anfang; // das Glied, an dem der Parser sie gerufen hat
    g32 bindung;         // als Operator: so stark bindet der rechte Operand mindestens

    SSS_knoten_t* wurzel; // ersetzen, eingreifen: der Knoten, um den es geht
    uint32_t zeitpunkt;
    SEM_datentyp_t* ziel; // SSS_FEHLER_UMWANDLUNG
    n8 stempel[4];        // SYN_knoten_t.eingriffe für neue Knoten

    struct ERW_bau_t* bau; // Backend und Durchlauf

    uint32_t dienst; // Editor
    g32 glied_ab;    // Nummer des Glieds für `Vorschau` 0
    SPF_editor_antwort_t* antwort;
};

static SEM_datentyp_t* erw_typ_vorab(SSS_lauf_t* lauf, SSS_knoten_t* knoten);
static w32 erw_ist_feldname(const SSS_knoten_t* knoten);

g32
spf_erweiterung_knotenart(g32 art)
{
    // Ohne `default`: Der Übersetzer warnt, wenn hier eine Knotenart fehlt
#define ART(N) case AST_KNOTEN_##N: return SSS_KNOTEN_##N;
    switch ((AST_knoten_art_e)art)
    {
        ART(DATEI) ART(AUSDRUCK_UNGÜLTIG) ART(AUSDRUCK_GANZZAHL) ART(AUSDRUCK_DEZIMALZAHL) ART(AUSDRUCK_TEXT)
        ART(AUSDRUCK_BEZEICHNER) ART(AUSDRUCK_KLAMMER) ART(AUSDRUCK_BINÄR) ART(AUSDRUCK_UNÄR)
        ART(AUSDRUCK_EIGENSCHAFT) ART(AUSDRUCK_INDEX) ART(AUSDRUCK_AUFRUF) ART(AUSDRUCK_REIHE) ART(AUSDRUCK_IMPORT)
        ART(AUSDRUCK_KOMPOSITUM) ART(AUSDRUCK_AUSFÜHREN) ART(AUSDRUCK_ROUTINE) ART(AUSDRUCK_VARIANTE)
        ART(AUSDRUCK_SCHABLONE) ART(AUSDRUCK_ZERLEGEN) ART(AUSDRUCK_WEICHE) ART(AUSDRUCK_VARIANTE_KURZ)
        ART(AUSDRUCK_VARIANTE_KONSTRUKT) ART(AUSDRUCK_ODER_ERGO) ART(AUSDRUCK_VERTRAG) ART(AUSDRUCK_TYP_ALIAS)
        ART(AUSDRUCK_GENERIK_INSTANZ) ART(AUSDRUCK_TYP_ALS) ART(AUSDRUCK_UNDEFINIERT) ART(AUSDRUCK_VARIADISCH)
        ART(AUSDRUCK_TYP) ART(AUSDRUCK_EINBETTEN) ART(AUSDRUCK_VEREINIGUNG) ART(AUSDRUCK_ERWEITERUNG) ART(AUSDRUCK_CODE)
        ART(SPEZIFIZIERUNG_UNGÜLTIG)
        ART(SPEZIFIZIERUNG_BEZEICHNER) ART(SPEZIFIZIERUNG_FELD) ART(SPEZIFIZIERUNG_ZEIGER)
        ART(SPEZIFIZIERUNG_ROUTINE) ART(SPEZIFIZIERUNG_DYN) ART(SPEZIFIZIERUNG_ASSOZIIERT)
        ART(DEKLARATION_UNGÜLTIG) ART(DEKLARATION_VARIABLE) ART(DEKLARATION_SCHABLONE) ART(DEKLARATION_ROUTINE)
        ART(DEKLARATION_IMPORT) ART(DEKLARATION_VARIANTE) ART(DEKLARATION_VERTRAG) ART(DEKLARATION_TYP_ALIAS)
        ART(DEKLARATION_IMPL) ART(DEKLARATION_UMGEBUNG_FELD) ART(DEKLARATION_BIBLIOTHEK) ART(DEKLARATION_FREMD_TYP)
        ART(DEKLARATION_KONSTANTE) ART(DEKLARATION_VEREINIGUNG) ART(ANWEISUNG_UNGÜLTIG) ART(ANWEISUNG_ZUWEISUNG)
        ART(ANWEISUNG_WENN) ART(ANWEISUNG_FÜR) ART(ANWEISUNG_BLOCK) ART(ANWEISUNG_DEKLARATION)
        ART(ANWEISUNG_IMPORT) ART(ANWEISUNG_LADE) ART(ANWEISUNG_AUSDRUCK) ART(ANWEISUNG_FINAL)
        ART(ANWEISUNG_WEICHE) ART(ANWEISUNG_SOLANGE) ART(ANWEISUNG_WEITER) ART(ANWEISUNG_SPRUNG)
        ART(ANWEISUNG_RAUS) ART(ANWEISUNG_MARKIERUNG) ART(ANWEISUNG_AUSGABE) ART(ANWEISUNG_WERT)
        ART(ANWEISUNG_MEHRFACH_BINDUNG) ART(ANWEISUNG_ANNAHME) ART(ANWEISUNG_UNERREICHBAR)
        ART(ANWEISUNG_MIT) ART(ANWEISUNG_BEDINGT) ART(ANWEISUNG_FEHLER)
        ART(ANWEISUNG_MIT_RAHMEN) ART(ANWEISUNG_ERWEITERUNG)
        case AST_KNOTEN_ANWEISUNG_RES: return SSS_KNOTEN_ANWEISUNG_ERGO;
        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG: return SSS_KNOTEN_ANWEISUNG_MIT_UMGEBUNG;
    }
#undef ART
    return 0;
}

static SSS_text_t
erw_text(BIS_text_t text)
{
    return (SSS_text_t){ .daten = text.daten != NULL ? text.daten : "", .größe = text.größe };
}

// Vor `Ausführen` stehen die Anweisungen der Dateiebene in dessen Rumpf (sem_globale_anweisungen_der_hauptmethode_
// zuordnen). Eine Erweiterung sieht sie schon in der Datei und hier den geschriebenen Rumpf
static SYN_knoten_t*
erw_geschrieben(const SSS_lauf_t* lauf, SYN_knoten_t* k)
{
    return lauf->semantik != NULL && k == lauf->semantik->hauptblock ? lauf->semantik->hauptrumpf : k;
}

static void
erw_kinder_sammeln(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    if (knoten->gesammelt)
    {
        return;
    }
    knoten->gesammelt = true;
    BIS_speicher_t* sp = lauf->speicher;
    BIS_Feld(SYN_platz_t) plätze;
    if (knoten->knoten == NULL)
    {
        plätze = bis_feld_zgr(sp, (g32)sizeof(SYN_platz_t));
        syn_platz_liste(sp, &plätze, &lauf->semantik->asb->anweisungen, SYN_KONTEXT_ANWEISUNG_DATEI);
    }
    else
    {
        plätze = syn_kinder_sammeln(sp, knoten->knoten);
    }
    g32 anzahl = bis_feld_anzahl(plätze);
    if (anzahl == 0)
    {
        return;
    }
    knoten->kinder = sp->Anfordern(sp, (g64)anzahl * (g64)sizeof(SSS_knoten_t));
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* k = erw_geschrieben(lauf, ((SYN_platz_t*)bis_feld_zgr_element(plätze, i))->kind);
        // Mit `#lade` und bei mehreren Quellen stehen hier auch die Anweisungen anderer Dateien
        if (knoten->knoten == NULL && !bis_text_ist_gleich(spf_stelle_datei(&k->spanne.von), lauf->quelle))
        {
            continue;
        }
        knoten->kinder[knoten->anzahl++] = (SSS_knoten_t){ .knoten = k, .eltern = knoten };
    }
}

static uint32_t
erw_art(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    (void)lauf;
    if (knoten == NULL)
    {
        return 0;
    }
    return knoten->knoten == NULL ? SSS_KNOTEN_DATEI : (uint32_t)spf_erweiterung_knotenart(knoten->knoten->art);
}

static SSS_knoten_t*
erw_eltern(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    (void)lauf;
    return knoten != NULL ? knoten->eltern : NULL;
}

static int64_t
erw_kinderzahl(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return 0;
    }
    erw_kinder_sammeln(lauf, knoten);
    return knoten->anzahl;
}

static SSS_knoten_t*
erw_kind(SSS_lauf_t* lauf, SSS_knoten_t* knoten, int64_t index)
{
    return index >= 0 && index < erw_kinderzahl(lauf, knoten) ? &knoten->kinder[index] : NULL;
}

static SSS_text_t
erw_name(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return erw_text(bis_text(""));
    }
    const SYN_knoten_t* k = knoten->knoten;
    if (k != NULL && (k->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG || k->art == AST_KNOTEN_ANWEISUNG_ERWEITERUNG))
    {
        return erw_text(k->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG
            ? k->ausdruck->eigener->text : k->anweisung->eigener->text);
    }
    return erw_text(k != NULL ? syn_knoten_name(k) : lauf->quelle);
}

static SSS_text_t
erw_quelltext(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return erw_text(bis_text(""));
    }
    return erw_text(knoten->knoten != NULL ? syn_knoten_quelltext(knoten->knoten) : lauf->inhalt);
}

static void
erw_stelle_schreiben(const SPF_spanne_t* s, SSS_stelle_t* erg)
{
    erg->datei = erw_text(spf_stelle_datei(&s->von));
    if (spf_stelle_text(&s->von).daten != NULL)
    {
        SPF_quelle_position_t p = spf_quelle_position_aus_text(spf_stelle_text(&s->von), s->von.versatz);
        erg->anfang = s->von.versatz;
        erg->ende = s->bis.versatz > s->von.versatz ? s->bis.versatz : s->von.versatz;
        erg->zeile = p.zeile;
        erg->spalte = p.spalte_utf8;
    }
}

static void
erw_stelle(SSS_lauf_t* lauf, SSS_knoten_t* knoten, SSS_stelle_t* erg)
{
    if (erg == NULL)
    {
        return;
    }
    *erg = (SSS_stelle_t){ .datei = erw_text(bis_text("")) };
    if (knoten == NULL)
    {
        return;
    }
    if (knoten->knoten == NULL)
    {
        *erg = (SSS_stelle_t){ .datei = erw_text(lauf->quelle), .ende = lauf->inhalt.größe, .zeile = 1, .spalte = 1 };
        return;
    }
    erw_stelle_schreiben(&knoten->knoten->spanne, erg);
}

static SSS_text_t
erw_typname(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    const SYN_knoten_t* k = knoten != NULL ? knoten->knoten : NULL;
    SEM_datentyp_t* dt = k != NULL ? k->datentyp : NULL;
    w32 vorher = lauf->phase == ERW_PHASE_ERSETZEN ||
        (lauf->phase == ERW_PHASE_EINGREIFEN && lauf->zeitpunkt == SSS_VOR_PRÜFUNG);
    if (k != NULL && vorher)
    {
        // Den eigenen Typ gibt es noch nicht: Danach zu fragen hieße, dieselbe Erweiterung noch einmal zu rufen
        dt = k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK && knoten != lauf->wurzel && !erw_ist_feldname(knoten)
            ? erw_typ_vorab(lauf, knoten) : NULL;
    }
    else if (dt == NULL && k != NULL && k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK &&
        lauf->phase == ERW_PHASE_EINGREIFEN && lauf->zeitpunkt == SSS_STATT_FEHLER && knoten != lauf->wurzel &&
        !erw_ist_feldname(knoten))
    {
        // Gibt es die Methode nicht, sind ihre Argumente noch nicht geprüft
        sem_überladung_argument_vorab(lauf->schöpfer->pspeicher, lauf->semantik, knoten->knoten);
        dt = k->datentyp;
    }
    // Der Name einer Deklaration hat ihren Typ. Bei mehreren Namen steht er nur fest, wenn er im Quelltext steht
    if (dt == NULL && k != NULL && k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && knoten->eltern != NULL)
    {
        const SYN_knoten_t* e = knoten->eltern->knoten;
        w32 dekl = e != NULL && e->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && e->deklaration != NULL &&
            (bis_feld_anzahl(e->deklaration->namen) == 1 || e->deklaration->spezifizierung != NULL);
        for (g32 i = 0; dekl && i < bis_feld_anzahl(e->deklaration->namen); ++i)
        {
            if (bis_feld_zgr_element(e->deklaration->namen, i) == knoten->knoten)
            {
                k = e;
            }
        }
    }
    if (k != NULL && k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION && k->anweisung != NULL)
    {
        k = k->anweisung->deklaration.deklaration;
    }
    if (dt == NULL && k != NULL && k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && k->deklaration != NULL)
    {
        dt = k->deklaration->symbol != NULL ? k->deklaration->symbol->datentyp : k->datentyp;
    }
    if (!Datentyp_Gültig(dt) || dt->ist_generisch_vorlage)
    {
        return erw_text(bis_text(""));
    }
    return erw_text(sem_typ_kurzname(lauf->speicher, dt));
}

static void
erw_melden_an(SSS_lauf_t* lauf, uint32_t schwere, SPF_spanne_t spanne, SSS_text_t text)
{
    if (lauf->diagnostik == NULL)
    {
        return;
    }
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    g64 größe = text.daten != NULL && text.größe > 0 ? text.größe : 0;
    char* kopie = sp->Anfordern(sp, größe + lauf->erweiterung->name.größe + 32);
    snprintf(kopie, (size_t)(größe + lauf->erweiterung->name.größe + 32), "%.*s (Erweiterung »%s«)", (int)größe,
        größe > 0 ? text.daten : "", lauf->erweiterung->name.daten);
    spf_diagnostik_melden_fehler(sp, lauf->diagnostik, spanne,
        spf_fehler_mit_schwere(sp, bis_text(kopie), SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG,
            schwere == SSS_SCHWERE_WARNUNG ? SPF_DIAGNOSTIK_SCHWERE_WARNUNG : SPF_DIAGNOSTIK_SCHWERE_FEHLER));
}

static void
erw_melden(SSS_lauf_t* lauf, uint32_t schwere, SSS_knoten_t* knoten, SSS_text_t text)
{
    erw_melden_an(lauf, schwere, knoten != NULL && knoten->knoten != NULL ? knoten->knoten->spanne : lauf->hier, text);
}

#include "spf/erweiterung_syntax.c"
#include "spf/erweiterung_eingriff.c"
#include "spf/erweiterung_backend.c"
#include "spf/erweiterung_durchlauf.c"
#include "spf/erweiterung_editor.c"

static const SSS_ersteller_t erw_ersteller = {
    .version = SSS_ERWEITERUNG_VERSION,
    .Art = erw_art,
    .Eltern = erw_eltern,
    .Kinderzahl = erw_kinderzahl,
    .Kind = erw_kind,
    .Name = erw_name,
    .Quelltext = erw_quelltext,
    .Stelle = erw_stelle,
    .Typname = erw_typname,
    .Melden = erw_melden,
    .Speicher = erw_dateispeicher,
    .Auslöser = erw_auslöser,
    .Klasse = erw_klasse,
    .Rohblock = erw_rohblock,
    .Operator = erw_operator,
    .Glied = erw_glied,
    .Sss = erw_sss,
    .Stattdessen = erw_stattdessen,
    .Vorschau = erw_vorschau,
    .Weiter = erw_weiter,
    .Erwarte = erw_erwarte,
    .Lesen = erw_lesen,
    .Eigener = erw_eigener,
    .Anhängen = erw_anhängen,
    .Nummer = erw_nummer,
    .Benutzt = erw_benutzt,
    .Vorlage = erw_vorlage,
    .Eingriff = erw_eingriff,
    .Zieltyp = erw_zieltyp,
    .Zeichen = erw_zeichen,
    .Backend = erw_backend,
    .Kann = erw_kann,
    .KannBefehl = erw_kann_befehl,
    .Programm = erw_programm,
    .Routine = erw_routine,
    .ParameterTyp = erw_parameter_typ,
    .ParameterMerkmale = erw_parameter_merkmale,
    .RückgabeTyp = erw_rückgabe_typ,
    .WertTyp = erw_wert_typ,
    .Befehlszahl = erw_befehlszahl,
    .Blockparameter = erw_blockparameter,
    .Befehl = erw_befehl,
    .Argument = erw_argument,
    .BefehlStelle = erw_befehl_stelle,
    .Global = erw_global,
    .Vtablelänge = erw_vtable_länge,
    .Vtableroutine = erw_vtable_routine,
    .Festtext = erw_festtext,
    .Bibliothek = erw_bibliothek,
    .Ausgabepfad = erw_ausgabepfad,
    .Ausgeben = erw_ausgeben,
    .MeldenBefehl = erw_melden_befehl,
    .Durchlauf = erw_durchlauf,
    .NeuerWert = erw_neuer_wert,
    .NeuerBlock = erw_neuer_block,
    .NeuerBlockparameter = erw_neuer_blockparameter,
    .TeileBlock = erw_teile_block,
    .FügeBefehlEin = erw_füge_befehl_ein,
    .ErsetzeBefehl = erw_ersetze_befehl,
    .EntferneBefehl = erw_entferne_befehl,
    .ErsetzeWert = erw_ersetze_wert,
    .NeuerText = erw_neuer_text,
    .NeuesGlobal = erw_neues_global,
    .Frontend = erw_frontend,
    .MeldenBereich = erw_melden_bereich,
    .Zeige = erw_zeige,
    .Sprungziel = erw_sprungziel,
    .Vorschlag = erw_vorschlag,
    .Vtabletafel = erw_vtable_tafel,
};

// --- Ausführen -----------------------------------------------------------------------------------

static void
erw_datei_prüfen(SPF_schöpfer_t* schöpfer, SEM_t* semantik, SPF_datei_erweiterung_t* von, const SPF_stelle_t* stelle)
{
    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_DATEI,
        .speicher = &speicher,
        .schöpfer = schöpfer,
        .semantik = semantik,
        .erweiterung = von->erweiterung,
        .von = von,
        .diagnostik = semantik->diagnostik,
        .hier = { .von = { .quelle = stelle->quelle } },
        .quelle = spf_stelle_datei(stelle),
        .inhalt = spf_stelle_text(stelle),
    };
    erw_betreten(schöpfer->erweiterungen);
    von->erweiterung->Datei(&erw_ersteller, &lauf, &lauf.datei);
    erw_verlassen(schöpfer->erweiterungen);
    bis_speicher_arena_zerstören(&speicher);
}

void
spf_erweiterungen_ausführen(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    SPF_datei_erweiterungen_t* dateien = schöpfer->datei_erweiterungen;
    if (bis_sf_anzahl(&dateien->liste) == 0 || semantik->asb == NULL || spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return;
    }
    if (dateien->fehlt)
    {
        SPF_diagnostik_t* übrig = spf_diagnostik(schöpfer->pspeicher);
        for (g32 i = 0; i < bis_feld_anzahl(semantik->diagnostik->meldungen); ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
            if (m != NULL && m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_ERWEITERUNG)
            {
                spf_diagnostik_melden(schöpfer->pspeicher, übrig, m);
            }
        }
        semantik->diagnostik->meldungen = übrig->meldungen;
        return;
    }
    // Ein Modul, das ein Teilprogramm für `#wenn` oder eine Konstante lädt, kommt im Programm noch einmal
    if (spf_diagnostik_hat_fehler(*semantik->diagnostik) || schöpfer->module->teilprogramm != NULL
        || spf_modulvorrat_lädt(schöpfer))
    {
        return;
    }

    for (n64 i = 0; i < bis_sf_anzahl(&dateien->liste); ++i)
    {
        SPF_datei_erweiterung_t* da = bis_sf_element(&dateien->liste, i);
        if (da->überholt || da->für != NULL || da->erweiterung->Datei == NULL)
        {
            continue;
        }
        for (g32 k = 0; k < bis_feld_anzahl(semantik->asb->anweisungen); ++k)
        {
            const SYN_knoten_t* anw = bis_feld_zgr_element(semantik->asb->anweisungen, k);
            if (anw != NULL && bis_text_ist_gleich(spf_stelle_datei(&anw->spanne.von), da->quelle))
            {
                erw_datei_prüfen(schöpfer, semantik, da, &anw->spanne.von);
                break;
            }
        }
    }
}
