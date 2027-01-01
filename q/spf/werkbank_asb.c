// Syntaxbaum-Zugriff und -Umbau für Werkbänke (k/workbench.md, Stufe 2c).
// Eingebunden von q/spf/werkbank.c.

#include "spf/asb.h"
#include "spf/asb_kinder.h"
#include "spf/lexer.h"
#include "spf/quelle.h"
#include "spf/syntax.h"

// Aktionen für `WerkbankKnotenÄndern` (Nummern wie in d/std/ersteller.sss)
enum
{
    WB_KNOTEN_AKTION_ERSETZE = 0,
    WB_KNOTEN_AKTION_FÜGE_DAVOR_EIN,
    WB_KNOTEN_AKTION_FÜGE_DANACH_EIN,
    WB_KNOTEN_AKTION_ENTFERNE,
};

// Symbolfelder für `WerkbankKnotenSymbol` (Nummern wie in d/std/ersteller.sss)
enum
{
    WB_KNOTEN_SYMBOL_TYP = 0,
    WB_KNOTEN_SYMBOL_BEZUG,
};

static n64
wb_asb_handle_packen(n64 bank_kennung, n64 idx)
{
    return (bank_kennung << 32) | (idx & 0xFFFFFFFFULL);
}

static BIS_text_t
wb_asb_pfad_normalisieren(BIS_speicher_t* sp, BIS_text_t pfad)
{
    if (pfad.größe <= 0 || pfad.daten == NULL)
    {
        return bis_text("");
    }
    char* kopie = sp->Anfordern(sp, (g64)pfad.größe + 1);
    for (g32 i = 0; i < pfad.größe; ++i)
    {
        char c = pfad.daten[i];
        kopie[i] = (c == '\\') ? '/' : c;
    }
    kopie[pfad.größe] = '\0';
    return bis_text(kopie);
}

static void
wb_asb_zustand_zurücksetzen(SPF_werkbank_t* bank)
{
    bis_sf_init(&bank->asb_dateien);
    bis_sf_init(&bank->asb_knoten);
    bank->asb_id_zu_handle = NULL;
    bank->asb_umbau_nr = 0;
}

static BIS_text_t
wb_asb_id_schlüssel(char puffer[32], g64 id)
{
    int n = snprintf(puffer, 32, "%lld", (long long)id);
    if (n < 0)
    {
        n = 0;
    }
    return (BIS_text_t){ .daten = puffer, .größe = n, .länge = n };
}

static n64
wb_asb_handle_für_id_suchen(SPF_werkbank_t* bank, g64 id)
{
    if (bank->asb_id_zu_handle == NULL || id == 0)
    {
        return 0;
    }
    char puffer[32];
    void* gefunden = bis_tabelle_suchen(bank->asb_id_zu_handle, wb_asb_id_schlüssel(puffer, id));
    return (n64)(uintptr_t)gefunden;
}

static void
wb_asb_id_eintragen(SPF_werkbank_t* bank, g64 id, n64 idx)
{
    if (id == 0 || bank->bau_speicher == NULL)
    {
        return;
    }
    if (bank->asb_id_zu_handle == NULL)
    {
        bank->asb_id_zu_handle = bis_tabelle_erstellen(bank->bau_speicher);
        bis_tabelle_init(bank->bau_speicher, bank->asb_id_zu_handle, 512);
    }
    char puffer[32];
    BIS_text_t roh = wb_asb_id_schlüssel(puffer, id);
    BIS_text_t schlüssel = wb_selbst_arena_text(bank->bau_speicher, roh.daten, roh.größe);
    bis_tabelle_setzen(bank->bau_speicher, bank->asb_id_zu_handle, schlüssel, (void*)(uintptr_t)idx);
}

static n64
wb_asb_knoten_registrieren(
    SPF_werkbank_t* bank, g32 datei_idx, SYN_knoten_t* knoten, n64 eltern_idx, SYN_kontext_e rolle)
{
    if (knoten == NULL || bank->bau_speicher == NULL)
    {
        return 0;
    }
    n64 vorhanden = wb_asb_handle_für_id_suchen(bank, knoten->id);
    if (vorhanden != 0 && vorhanden <= bis_sf_anzahl(&bank->asb_knoten))
    {
        wb_asb_knoten_t* e = bis_sf_element(&bank->asb_knoten, vorhanden - 1);
        if (!e->entfernt)
        {
            e->knoten = knoten;
            if (eltern_idx != 0)
            {
                e->eltern_idx = eltern_idx;
            }
            if (rolle != SYN_KONTEXT_KEINER)
            {
                e->rolle = (g32)rolle;
            }
            return vorhanden;
        }
    }
    wb_asb_knoten_t eintrag = {
        .ist_wurzel = false,
        .entfernt = false,
        .datei_idx = datei_idx,
        .knoten_id = knoten->id,
        .knoten = knoten,
        .eltern_idx = eltern_idx,
        .rolle = (g32)rolle,
    };
    bis_sf_hinzufügen(bank->bau_speicher, &bank->asb_knoten, eintrag);
    n64 idx = bis_sf_anzahl(&bank->asb_knoten);
    wb_asb_id_eintragen(bank, knoten->id, idx);
    return idx;
}

// Kinder eines Eintrags (Lesen, Ändern, Re-Indizieren); für alles außer der Datei gilt syn_kinder_sammeln
static BIS_Feld(SYN_platz_t)
wb_asb_kinder_sammeln(BIS_speicher_t* sp, SPF_werkbank_t* bank, const wb_asb_knoten_t* eintrag)
{
    BIS_Feld(SYN_platz_t) aus = bis_feld_zgr(sp, (g32)sizeof(SYN_platz_t));
    if (eintrag == NULL)
    {
        return aus;
    }
    if (eintrag->ist_wurzel)
    {
        if (eintrag->datei_idx >= 0 && (n64)eintrag->datei_idx < bis_sf_anzahl(&bank->asb_dateien))
        {
            wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, (n64)eintrag->datei_idx);
            if (d->nach_semantik && bis_sf_anzahl(&d->top_level_handles) > 0)
            {
                for (n64 i = 0; i < bis_sf_anzahl(&d->top_level_handles); ++i)
                {
                    n64 h = bis_sf_wert(&d->top_level_handles, i);
                    if (h == 0 || h > bis_sf_anzahl(&bank->asb_knoten))
                    {
                        continue;
                    }
                    wb_asb_knoten_t* k = bis_sf_element(&bank->asb_knoten, h - 1);
                    if (k->entfernt || k->knoten == NULL)
                    {
                        continue;
                    }
                    SYN_platz_t s = {
                        .kind = k->knoten,
                        .ist_liste = false,
                        .optional = false,
                        .liste = NULL,
                        .listen_idx = -1,
                        .einzelfeld = NULL,
                        .kontext = SYN_KONTEXT_ANWEISUNG_DATEI,
                    };
                    bis_feld_zgr_hinzufügen(sp, &aus, &s);
                }
            }
            else if (d->asb != NULL)
            {
                syn_platz_liste(sp, &aus, &d->asb->anweisungen, SYN_KONTEXT_ANWEISUNG_DATEI);
            }
        }
        return aus;
    }

    return syn_kinder_sammeln(sp, eintrag->knoten);
}

// Nach jeder Listen-Umbildung: Zeiger aller bekannten Handles für Elemente dieser Liste nachziehen
static void
wb_asb_liste_handles_aktualisieren(SPF_werkbank_t* bank, BIS_feld_t* liste, n64 eltern_idx, SYN_kontext_e rolle)
{
    if (liste == NULL)
    {
        return;
    }
    g32 anzahl = bis_feld_anzahl(*liste);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(*liste, i);
        if (k == NULL)
        {
            continue;
        }
        n64 h = wb_asb_handle_für_id_suchen(bank, k->id);
        if (h != 0 && h <= bis_sf_anzahl(&bank->asb_knoten))
        {
            wb_asb_knoten_t* e = bis_sf_element(&bank->asb_knoten, h - 1);
            if (!e->entfernt)
            {
                e->knoten = k;
                if (eltern_idx != 0)
                {
                    e->eltern_idx = eltern_idx;
                }
                if (rolle != SYN_KONTEXT_KEINER)
                {
                    e->rolle = (g32)rolle;
                }
            }
        }
    }
}

// Markiert einen Knoten (und rekursiv alle bekannten Nachkommen) als entfernt
static void
wb_asb_nachkommen_entfernen(SPF_werkbank_t* bank, SYN_knoten_t* knoten, w32 inkl_selbst)
{
    if (knoten == NULL || bank->bau_speicher == NULL)
    {
        return;
    }
    wb_asb_knoten_t temp = { .ist_wurzel = false, .knoten = knoten };
    BIS_Feld(SYN_platz_t) kinder = wb_asb_kinder_sammeln(bank->bau_speicher, bank, &temp);
    for (g32 i = 0; i < bis_feld_anzahl(kinder); ++i)
    {
        SYN_platz_t* s = bis_feld_zgr_element(kinder, i);
        if (s != NULL && s->kind != NULL)
        {
            wb_asb_nachkommen_entfernen(bank, s->kind, true);
        }
    }
    if (inkl_selbst)
    {
        n64 h = wb_asb_handle_für_id_suchen(bank, knoten->id);
        if (h != 0 && h <= bis_sf_anzahl(&bank->asb_knoten))
        {
            wb_asb_knoten_t* e = bis_sf_element(&bank->asb_knoten, h - 1);
            e->entfernt = true;
            e->knoten = NULL;
        }
    }
}

// Rekursives Re-Indizieren aller bekannten Handles nach der Semantik (über die stabile `knoten->id`)
static void
wb_asb_knoten_reindizieren(
    SPF_werkbank_t* bank, g32 datei_idx, SYN_knoten_t* knoten, n64 eltern_idx, g32 tiefe)
{
    if (knoten == NULL || tiefe > 256)
    {
        return;
    }
    n64 h = wb_asb_handle_für_id_suchen(bank, knoten->id);
    n64 mein_idx = h;
    if (h != 0 && h <= bis_sf_anzahl(&bank->asb_knoten))
    {
        wb_asb_knoten_t* e = bis_sf_element(&bank->asb_knoten, h - 1);
        if (!e->entfernt)
        {
            e->knoten = knoten;
            if (eltern_idx != 0 && e->eltern_idx == 0)
            {
                e->eltern_idx = eltern_idx;
            }
        }
    }
    wb_asb_knoten_t temp = { .ist_wurzel = false, .datei_idx = datei_idx, .knoten = knoten };
    BIS_Feld(SYN_platz_t) kinder = wb_asb_kinder_sammeln(bank->bau_speicher, bank, &temp);
    for (g32 i = 0; i < bis_feld_anzahl(kinder); ++i)
    {
        SYN_platz_t* s = bis_feld_zgr_element(kinder, i);
        if (s != NULL && s->kind != NULL)
        {
            wb_asb_knoten_reindizieren(bank, datei_idx, s->kind, mein_idx, tiefe + 1);
        }
    }
}

// Registriert eine geparste Datei beim `SYNTAX_ANALYSE_BEENDET`-Ereignis (vor Beginn der Semantik)
static void
wb_asb_datei_registrieren(SPF_werkbank_t* bank, BIS_text_t dateiname, SYN_asb_t* asb)
{
    if (asb == NULL || bank->bau_speicher == NULL)
    {
        return;
    }
    BIS_speicher_t* sp = bank->bau_speicher;
    BIS_text_t name = dateiname.größe > 0 ? dateiname : asb->dateiname;
    BIS_text_t norm = wb_asb_pfad_normalisieren(sp, name);

    // Quelltext der Datei aus der ersten Anweisung mit gültiger Spanne merken
    BIS_text_t quelltext = bis_text("");
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (anw != NULL && spf_stelle_text(&anw->spanne.von).daten != NULL && spf_stelle_text(&anw->spanne.von).größe > 0 &&
            bis_text_ist_gleich(spf_stelle_datei(&anw->spanne.von), name))
        {
            quelltext = spf_stelle_text(&anw->spanne.von);
            break;
        }
    }

    // Falls dieselbe Datei erneut geparst wurde, bestehenden Eintrag aktualisieren
    for (n64 i = 0; i < bis_sf_anzahl(&bank->asb_dateien); ++i)
    {
        wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
        if (bis_text_ist_gleich(d->norm_pfad, norm))
        {
            d->asb = asb;
            d->quelltext = quelltext;
            d->änderbar = true;
            d->nach_semantik = false;
            bis_sf_init(&d->top_level_handles);
            return;
        }
    }

    g32 datei_idx = (g32)bis_sf_anzahl(&bank->asb_dateien);
    wb_asb_knoten_t wurzel = {
        .ist_wurzel = true,
        .entfernt = false,
        .datei_idx = datei_idx,
        .knoten_id = 0,
        .knoten = NULL,
        .eltern_idx = 0,
        .rolle = SYN_KONTEXT_KEINER,
    };
    bis_sf_hinzufügen(sp, &bank->asb_knoten, wurzel);
    n64 wurzel_idx = bis_sf_anzahl(&bank->asb_knoten);

    wb_asb_datei_t datei = {
        .dateiname = werkbank_kopie(sp, name),
        .norm_pfad = norm,
        .quelltext = quelltext,
        .asb = asb,
        .semantik = NULL,
        .wurzel_idx = wurzel_idx,
        .änderbar = true,
        .nach_semantik = false,
        .ist_modul = false,
    };
    bis_sf_init(&datei.top_level_handles);
    bis_sf_hinzufügen(sp, &bank->asb_dateien, datei);
}

static void
wb_asb_semantik_begonnen(SPF_werkbank_t* bank, SEM_t* semantik)
{
    if (semantik == NULL)
    {
        return;
    }
    if (semantik->ist_modul && semantik->asb != NULL)
    {
        BIS_text_t norm = wb_asb_pfad_normalisieren(bank->bau_speicher, semantik->asb->dateiname);
        for (n64 i = 0; i < bis_sf_anzahl(&bank->asb_dateien); ++i)
        {
            wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
            if (d->asb == semantik->asb || bis_text_ist_gleich(d->norm_pfad, norm))
            {
                d->änderbar = false;
                d->ist_modul = true;
            }
        }
    }
    else
    {
        // Hauptprogramm beginnt Semantik: alle nicht-Modul-Dateien sperren
        for (n64 i = 0; i < bis_sf_anzahl(&bank->asb_dateien); ++i)
        {
            wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
            if (!d->ist_modul)
            {
                d->änderbar = false;
            }
        }
    }
}

static void
wb_asb_semantik_beendet(SPF_werkbank_t* bank, SEM_t* semantik, SYN_asb_t* asb)
{
    if (semantik == NULL || asb == NULL || bank->bau_speicher == NULL)
    {
        return;
    }
    BIS_speicher_t* sp = bank->bau_speicher;
    if (semantik->ist_modul)
    {
        BIS_text_t norm = wb_asb_pfad_normalisieren(sp, asb->dateiname);
        for (n64 i = 0; i < bis_sf_anzahl(&bank->asb_dateien); ++i)
        {
            wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
            if (d->asb == asb || bis_text_ist_gleich(d->norm_pfad, norm))
            {
                d->asb = asb;
                d->semantik = semantik;
                d->änderbar = false;
                d->nach_semantik = true;
                d->ist_modul = true;
                bis_sf_init(&d->top_level_handles);
                for (g32 k = 0; k < bis_feld_anzahl(asb->anweisungen); ++k)
                {
                    SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, k);
                    if (anw != NULL)
                    {
                        n64 h = wb_asb_knoten_registrieren(bank, (g32)i, anw, d->wurzel_idx, SYN_KONTEXT_ANWEISUNG_DATEI);
                        bis_sf_hinzufügen(sp, &d->top_level_handles, h);
                        wb_asb_knoten_reindizieren(bank, (g32)i, anw, d->wurzel_idx, 0);
                    }
                }
                break;
            }
        }
        return;
    }

    // Hauptprogramm: alle nicht-Modul-Dateien auf den semantik-geprüften `asb` re-indizieren.
    // Zunächst für jede Datei die Top-Level-IDs ihres bisherigen ASB merken, damit Mehrfachdateien
    // und `#lade`-Dateien auch nach der Zusammenführung ihre eigenen Top-Level-Knoten behalten.
    for (n64 i = 0; i < bis_sf_anzahl(&bank->asb_dateien); ++i)
    {
        wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
        if (d->ist_modul)
        {
            continue;
        }
        d->semantik = semantik;
        d->änderbar = false;
        d->nach_semantik = true;
        if (d->asb != NULL && bis_sf_anzahl(&d->top_level_handles) == 0)
        {
            for (g32 k = 0; k < bis_feld_anzahl(d->asb->anweisungen); ++k)
            {
                SYN_knoten_t* anw = bis_feld_zgr_element(d->asb->anweisungen, k);
                if (anw != NULL)
                {
                    n64 h = wb_asb_knoten_registrieren(bank, (g32)i, anw, d->wurzel_idx, SYN_KONTEXT_ANWEISUNG_DATEI);
                    bis_sf_hinzufügen(sp, &d->top_level_handles, h);
                }
            }
        }
    }

    // Alle Knoten im endgültigen `asb` anhand ihrer `knoten->id` aktualisieren
    for (g32 k = 0; k < bis_feld_anzahl(asb->anweisungen); ++k)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, k);
        if (anw != NULL)
        {
            wb_asb_knoten_reindizieren(bank, 0, anw, 0, 0);
        }
    }

    // Falls es nur eine Hauptdatei gibt oder neue Top-Level-Anweisungen dazukamen, direkt binden
    if (bis_sf_anzahl(&bank->asb_dateien) > 0)
    {
        wb_asb_datei_t* haupt = bis_sf_element(&bank->asb_dateien, 0);
        if (!haupt->ist_modul)
        {
            haupt->asb = asb;
            // Falls die Hauptdatei bisher genau alle Anweisungen des ASB enthielt (oder über #lade erweiterte)
            // bleiben top_level_handles erhalten; bei 1 Datei immer exakt `asb->anweisungen` nehmen.
            g32 anzahl_haupt = 0;
            for (n64 i = 0; i < bis_sf_anzahl(&bank->asb_dateien); ++i)
            {
                wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
                if (!d->ist_modul) anzahl_haupt += 1;
            }
            if (anzahl_haupt == 1)
            {
                bis_sf_init(&haupt->top_level_handles);
            }
        }
    }
}

// Sucht eine Datei zu `datei` (leer = erste Datei; sonst exakt, normalisiert oder mit Arbeitsverzeichnis)
static wb_asb_datei_t*
wb_asb_datei_suchen(SPF_werkbank_t* bank, BIS_text_t datei)
{
    n64 anzahl = bis_sf_anzahl(&bank->asb_dateien);
    if (anzahl == 0)
    {
        return NULL;
    }
    if (datei.größe == 0)
    {
        return bis_sf_element(&bank->asb_dateien, 0);
    }
    BIS_speicher_t* sp = bank->bau_speicher != NULL ? bank->bau_speicher : &bank->speicher;
    BIS_text_t norm = wb_asb_pfad_normalisieren(sp, datei);
    for (n64 i = 0; i < anzahl; ++i)
    {
        wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
        if (bis_text_ist_gleich(d->dateiname, datei) || bis_text_ist_gleich(d->norm_pfad, norm))
        {
            return d;
        }
    }
    if (bank->texte[WB_TEXT_ARBEITSVERZEICHNIS].größe > 0)
    {
        BIS_text_t mit_basis = wb_asb_pfad_normalisieren(sp, werkbank_pfad(bank, sp, datei));
        for (n64 i = 0; i < anzahl; ++i)
        {
            wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, i);
            if (bis_text_ist_gleich(d->norm_pfad, mit_basis))
            {
                return d;
            }
        }
    }
    return NULL;
}

// Löst eine `Knotenkennung` auf; zerstörte Werkbank oder entfernter Knoten -> Laufzeitfehler
static w32
wb_asb_handle_auflösen(
    SPF_werkbank_dienst_t* dienst, n64 raw, SPF_werkbank_t** bank_erg, wb_asb_knoten_t** eintrag_erg,
    n64* idx_erg, BIS_text_t* fehler)
{
    n64 bank_kennung = raw >> 32;
    n64 idx = raw & 0xFFFFFFFFULL;
    SPF_werkbank_t* bank = werkbank_suchen(dienst, bank_kennung);
    if (bank == NULL)
    {
        *fehler = bis_text("Diese Werkbank gibt es nicht (mehr)");
        return false;
    }
    if (idx == 0 || idx > bis_sf_anzahl(&bank->asb_knoten))
    {
        *fehler = bis_text("Ungültige Knotenkennung");
        return false;
    }
    wb_asb_knoten_t* eintrag = bis_sf_element(&bank->asb_knoten, idx - 1);
    if (eintrag->entfernt || (!eintrag->ist_wurzel && eintrag->knoten == NULL))
    {
        *fehler = bis_text("Knotenkennung verweist auf einen entfernten Knoten");
        return false;
    }
    *bank_erg = bank;
    *eintrag_erg = eintrag;
    if (idx_erg != NULL)
    {
        *idx_erg = idx;
    }
    return true;
}

// Schreibt einen Text in den Werkbank-VM-Speicherbereich (lebt bis Zerstöre) und gibt die Verbund-Adresse zurück
static w32
wb_asb_vm_text(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, BIS_text_t text, n64* ergebnis)
{
    wb_selbst_bauer_t b = { .bank = bank, .sicht = sicht };
    n64 kopf_adr = 0;
    n8* kopf = wb_selbst_speicher(&b, 16, 8, &kopf_adr);
    if (kopf == NULL)
    {
        return false;
    }
    wb_selbst_text_schreiben(&b, kopf, text);
    *ergebnis = kopf_adr;
    return true;
}

static BIS_text_t
wb_asb_knoten_name(SPF_werkbank_t* bank, const wb_asb_knoten_t* eintrag)
{
    if (eintrag->ist_wurzel)
    {
        wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, (n64)eintrag->datei_idx);
        return d->dateiname;
    }
    return syn_knoten_name(eintrag->knoten);
}

static BIS_text_t
wb_asb_knoten_quelltext(SPF_werkbank_t* bank, const wb_asb_knoten_t* eintrag)
{
    if (eintrag->ist_wurzel)
    {
        wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, (n64)eintrag->datei_idx);
        return d->quelltext;
    }
    return syn_knoten_quelltext(eintrag->knoten);
}

static SYN_ort_t
wb_asb_knoten_ort(SPF_werkbank_t* bank, const wb_asb_knoten_t* eintrag)
{
    if (eintrag->ist_wurzel)
    {
        const wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, (n64)eintrag->datei_idx);
        return syn_text_ort(d->dateiname, d->quelltext);
    }
    return syn_knoten_ort(eintrag->knoten);
}

// Ermittelt das Typ- oder Bezugs-Symbol eines Knotens (nur nach der Semantik; liefert 0 falls nicht vorhanden)
static n64
wb_asb_symbol_ermitteln(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, const wb_asb_knoten_t* eintrag, g32 feld)
{
    if (eintrag->ist_wurzel || eintrag->knoten == NULL || sicht == NULL ||
        sicht->selbst_schema == NULL || !sicht->selbst_schema->gültig)
    {
        return 0;
    }
    if (eintrag->datei_idx < 0 || (n64)eintrag->datei_idx >= bis_sf_anzahl(&bank->asb_dateien))
    {
        return 0;
    }
    wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, (n64)eintrag->datei_idx);
    if (!d->nach_semantik)
    {
        return 0;
    }
    SEM_t* sem = d->semantik != NULL ? d->semantik : bank->haupt_semantik;
    if (sem == NULL)
    {
        return 0;
    }
    wb_selbst_bauer_t b = {
        .bank = bank,
        .sicht = sicht,
        .sc = sicht->selbst_schema,
        .semantik = sem,
        .module = bank->module_speicher,
    };
    BIS_speicher_t* sp = bank->bau_speicher;
    SYN_knoten_t* k = eintrag->knoten;

    if (feld == WB_KNOTEN_SYMBOL_TYP)
    {
        SEM_datentyp_t* dt = k->datentyp;
        SYN_knoten_t* dekl_k = NULL;
        if (k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION && k->anweisung != NULL)
        {
            dekl_k = k->anweisung->deklaration.deklaration;
        }
        else if (k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION)
        {
            dekl_k = k;
        }
        if (dt == NULL && dekl_k != NULL && dekl_k->deklaration != NULL)
        {
            if (dekl_k->deklaration->symbol != NULL)
            {
                dt = dekl_k->deklaration->symbol->datentyp;
            }
            if (dt == NULL && dekl_k->deklaration->spezifizierung != NULL)
            {
                dt = dekl_k->deklaration->spezifizierung->datentyp;
            }
            if (dt == NULL && dekl_k->deklaration->initialisierung != NULL)
            {
                dt = dekl_k->deklaration->initialisierung->datentyp;
            }
        }
        if (!Datentyp_Gültig(dt))
        {
            return 0;
        }
        if (dt->ist_generisch_vorlage)
        {
            SYN_knoten_t* gk = dekl_k != NULL ? dekl_k : dt->deklaration;
            BIS_text_t name = dt->symbol != NULL && dt->symbol->name.größe > 0
                ? dt->symbol->name : syn_deklaration_name(gk);
            return wb_selbst_generisch(&b,
                wb_selbst_ort_schlüssel(sp, "G:", gk, name, gk != NULL ? (void*)gk : (void*)dt,
                    dt->modul_zone),
                wb_selbst_kurzname(sp, name), gk);
        }
        return wb_selbst_typ(&b, dt);
    }

    // Bezug(): aufgelöstes deklariertes Symbol (Routine, Typ, Modul, Generisch)
    SEM_symbol_t* sym = NULL;
    SYN_knoten_t* dekl_k = NULL;
    if (k->art == AST_KNOTEN_AUSDRUCK_AUFRUF && k->ausdruck != NULL)
    {
        sym = k->ausdruck->aufruf.aufgelöste_routine;
        if (sym == NULL)
        {
            sym = k->symbol;
        }
        if (sym == NULL && k->ausdruck->aufruf.basis != NULL)
        {
            sym = k->ausdruck->aufruf.basis->symbol;
        }
    }
    else if (k->art == AST_KNOTEN_AUSDRUCK_BINÄR && k->ausdruck != NULL)
    {
        sym = k->ausdruck->binär.operator_methode;
    }
    else if (k->art == AST_KNOTEN_AUSDRUCK_UNÄR && k->ausdruck != NULL)
    {
        sym = k->ausdruck->unär.operator_methode;
    }
    else if (k->art == AST_KNOTEN_AUSDRUCK_INDEX && k->ausdruck != NULL)
    {
        sym = k->ausdruck->index.index_methode;
    }
    else if (k->art == AST_KNOTEN_ANWEISUNG_MIT_RAHMEN && k->anweisung != NULL)
    {
        sym = k->anweisung->mit_rahmen.beende_sym;
    }
    else if (k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION && k->anweisung != NULL)
    {
        dekl_k = k->anweisung->deklaration.deklaration;
        if (dekl_k != NULL && dekl_k->deklaration != NULL)
        {
            sym = dekl_k->deklaration->symbol;
        }
    }
    else if (k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && k->deklaration != NULL)
    {
        dekl_k = k;
        sym = k->deklaration->symbol;
    }
    else
    {
        sym = k->symbol;
    }

    if (sym == NULL && k->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG && Datentyp_Gültig(k->datentyp))
    {
        return wb_selbst_typ(&b, k->datentyp);
    }
    if (sym == NULL)
    {
        return 0;
    }

    if (sym->art == SYM_ROUTINE)
    {
        SYN_knoten_t* rk = sym->knoten != NULL ? sym->knoten : dekl_k;
        if ((sym->datentyp != NULL && sym->datentyp->ist_generisch_vorlage) ||
            (rk != NULL && rk->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION &&
             bis_feld_anzahl(rk->deklaration->generik_parameter) > 0))
        {
            return wb_selbst_generisch(&b,
                wb_selbst_ort_schlüssel(sp, "G:", rk, sym->name, rk != NULL ? (void*)rk : (void*)sym,
                    wb_selbst_zone(sym, sem != NULL ? sem->global : NULL)),
                wb_selbst_kurzname(sp, sym->name), rk);
        }
        return wb_selbst_routine(&b,
            wb_selbst_ort_schlüssel(sp, "R:", rk, sym->name, sym, wb_selbst_zone(sym, sem != NULL ? sem->global : NULL)),
            wb_selbst_kurzname(sp, sym->name), sym->datentyp, rk);
    }
    if (sym->art == SYM_DATENTYP && Datentyp_Gültig(sym->datentyp))
    {
        SYN_knoten_t* tk = sym->knoten != NULL ? sym->knoten : dekl_k;
        if (sym->datentyp->ist_generisch_vorlage ||
            (tk != NULL && tk->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION &&
             bis_feld_anzahl(tk->deklaration->generik_parameter) > 0))
        {
            return wb_selbst_generisch(&b,
                wb_selbst_ort_schlüssel(sp, "G:", tk, sym->name, tk != NULL ? (void*)tk : (void*)sym,
                    wb_selbst_zone(sym, sem != NULL ? sem->global : NULL)),
                wb_selbst_kurzname(sp, sym->name), tk);
        }
        return wb_selbst_typ(&b, sym->datentyp);
    }
    if (sym->art == SYM_MODUL && bank->module_speicher != NULL)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&bank->module_speicher->module); ++i)
        {
            SPF_modul_t* m = bis_sf_element(&bank->module_speicher->module, i);
            if (m->status == SPF_MODUL_STATUS_GELADEN && m->zone == sym->zone && m->asb != NULL)
            {
                wb_selbst_bauer_t mb = b;
                mb.semantik = m->semantik != NULL ? m->semantik : sem;
                BIS_text_t schlüssel = wb_selbst_verbinden(sp, "M:", m->schlüssel, "", bis_text(""));
                return wb_selbst_modul_symbol(&mb, schlüssel, m->asb, m->zone, m->angaben);
            }
        }
    }
    return 0;
}

// Meldet eine Diagnose eines fehlgeschlagenen Syntaxbaum-Umbaus (über `werkbank_diagnose`, re-entrant)
static void
wb_asb_umbau_diagnose(SPF_werkbank_t* bank, SPF_spanne_t spanne, const char* text)
{
    BIS_speicher_t* sp = bank->bau_speicher != NULL ? bank->bau_speicher : &bank->speicher;
    SPF_fehler_t* f = spf_fehler(sp, werkbank_kopie(sp, bis_text((char*)text)), SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
    SPF_meldung_t* m = spf_meldung(sp, spanne, f);
    if (bank->läuft)
    {
        werkbank_diagnose(bank, m);
    }
    else if (bank->dienst->fehler_ausgabe != NULL)
    {
        spf_diagnostik_meldung_ausgeben(*m, werkbank_fehler_ausgabe(bank));
    }
}

static void
wb_asb_diagnostik_ausliefern(SPF_werkbank_t* bank, SPF_diagnostik_t* diag)
{
    if (diag == NULL)
    {
        return;
    }
    spf_diagnostik_sortieren(diag);
    for (g32 i = 0; i < bis_feld_anzahl(diag->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        if (m == NULL)
        {
            continue;
        }
        if (bank->läuft)
        {
            werkbank_diagnose(bank, m);
        }
        else if (bank->dienst->fehler_ausgabe != NULL)
        {
            spf_diagnostik_meldung_ausgeben(*m, werkbank_fehler_ausgabe(bank));
        }
    }
}

// Parst ein Quelltext-Fragment im Kontext ohne Ereignis-Rekursion; liefert geparste Knoten oder leer bei Fehler
static w32
wb_asb_fragment_parsen(
    SPF_werkbank_t* bank, wb_asb_datei_t* datei, SYN_kontext_e kontext,
    BIS_text_t quelltext, w32 mehrere_erlaubt, SPF_spanne_t fehler_spanne,
    BIS_Feld(SYN_knoten_t*)* erg_knoten)
{
    BIS_speicher_t* sp = bank->bau_speicher;
    *erg_knoten = bis_feld_zgr(sp, (g32)sizeof(SYN_knoten_t));

    if (quelltext.größe <= 0 || quelltext.daten == NULL)
    {
        wb_asb_umbau_diagnose(bank, fehler_spanne, "Leerer Quelltext für Syntaxbaum-Umbau.");
        return false;
    }

    // Kopie in die Bau-Arena: Spannen der neuen Knoten bleiben bis `Zerstöre` gültig
    BIS_text_t inhalt = werkbank_kopie(sp, quelltext);
    char name_puffer[64];
    bank->asb_umbau_nr += 1;
    int n = snprintf(name_puffer, sizeof(name_puffer), "<umbau:%d>", (int)bank->asb_umbau_nr);
    BIS_text_t frag_name = wb_selbst_arena_text(sp, name_puffer, n);

    // Temporärer Schöpfer ohne Ereignis-Empfänger: verhindert rekursive Ereignisse während eines Rückrufs
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t temp = spf_schöpfer(sp, &flüchtig, bank->dienst->bs);
    if (bank->schöpfer != NULL)
    {
        temp.intern = bank->schöpfer->intern;
        temp.module = bank->schöpfer->module;
        temp.ohne_sw = bank->schöpfer->ohne_sw;
        temp.ziel_sysv = bank->schöpfer->ziel_sysv;
        temp.ziel_web = bank->schöpfer->ziel_web;
        temp.sicherheits_modus = bank->schöpfer->sicherheits_modus;
        temp.erweiterungen = bank->schöpfer->erweiterungen;
        temp.datei_erweiterungen = bank->schöpfer->datei_erweiterungen;
        temp.datei_leser = bank->schöpfer->datei_leser;
        temp.datei_leser_kontext = bank->schöpfer->datei_leser_kontext;
    }

    SPF_diagnostik_t* diag = spf_diagnostik(sp);
    SPF_lexer_t* lexer = spf_lexer(sp, frag_name, inhalt);
    if (datei != NULL && datei->asb != NULL)
    {
        spf_erweiterungen_übernehmen(&temp, lexer, datei->asb->dateiname, INT32_MAX);
    }
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&temp, lexer, 0);
    spf_diagnostik_übernehmen(sp, diag, &lexer->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag))
    {
        wb_asb_diagnostik_ausliefern(bank, diag);
        bis_speicher_arena_zerstören(&flüchtig);
        return false;
    }

    SPF_syntax_t* syntax = spf_syntax(&temp, frag_name, glieder);
    if (datei != NULL && datei->asb != NULL)
    {
        syntax->geladene = datei->asb->geladene;
        syntax->auflösung = datei->asb->auflösung;
    }

    if (kontext == SYN_KONTEXT_ANWEISUNG_DATEI)
    {
        SYN_asb_t* frag_asb = spf_syn_starten(syntax, 0);
        spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);
        if (!spf_diagnostik_hat_fehler(*diag) && frag_asb != NULL)
        {
            for (g32 i = 0; i < bis_feld_anzahl(frag_asb->anweisungen); ++i)
            {
                SYN_knoten_t* k = bis_feld_zgr_element(frag_asb->anweisungen, i);
                if (k != NULL)
                {
                    bis_feld_zgr_hinzufügen(sp, erg_knoten, k);
                }
            }
        }
    }
    else if (kontext == SYN_KONTEXT_ANWEISUNG_BLOCK)
    {
        syntax->export_sperre = 1;
        while (!spf_syn_dateiende(syntax))
        {
            g32 vorher = syntax->glied_index;
            SYN_knoten_t* k = spf_syn_anweisung_einlesen(sp, syntax);
            spf_syn_passt(syntax, SPF_GLIED_PUNKT);
            if (syntax->glied_index == vorher || k == NULL || !Anweisung_Gültig(k))
            {
                if (!spf_diagnostik_hat_fehler(syntax->diagnostik))
                {
                    spf_diagnostik_melden_fehler_unbekannte_anweisung(
                        sp, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, k);
                }
                break;
            }
            bis_feld_zgr_hinzufügen(sp, erg_knoten, k);
            if (!mehrere_erlaubt)
            {
                break;
            }
        }
        spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);
    }
    else if (kontext == SYN_KONTEXT_AUSDRUCK)
    {
        for (;;)
        {
            g32 vorher = syntax->glied_index;
            SYN_knoten_t* k = spf_syn_ausdruck_einlesen(sp, syntax);
            if (syntax->glied_index == vorher || k == NULL || !Ausdruck_Gültig(k))
            {
                if (!spf_diagnostik_hat_fehler(syntax->diagnostik))
                {
                    spf_diagnostik_melden_fehler_ausdruck_erwartet(
                        sp, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, spf_syn_glied(syntax, 0));
                }
                break;
            }
            bis_feld_zgr_hinzufügen(sp, erg_knoten, k);
            if (!mehrere_erlaubt || !spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
            {
                break;
            }
        }
        spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);
    }
    else if (kontext == SYN_KONTEXT_SPEZIFIZIERUNG)
    {
        for (;;)
        {
            g32 vorher = syntax->glied_index;
            SYN_knoten_t* k = spf_syn_spezifizierung_einlesen(sp, syntax);
            if (syntax->glied_index == vorher || k == NULL || !Spezifizierung_Gültig(k))
            {
                if (!spf_diagnostik_hat_fehler(syntax->diagnostik))
                {
                    spf_diagnostik_melden_fehler_unbekannte_spezifizierung(
                        sp, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, k);
                }
                break;
            }
            bis_feld_zgr_hinzufügen(sp, erg_knoten, k);
            if (!mehrere_erlaubt || !spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
            {
                break;
            }
        }
        spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);
    }
    else if (kontext == SYN_KONTEXT_DEKLARATION || kontext == SYN_KONTEXT_PARAMETER ||
             kontext == SYN_KONTEXT_FELD || kontext == SYN_KONTEXT_IMPL_MITGLIED)
    {
        w32 mit_abschluss = kontext != SYN_KONTEXT_PARAMETER;
        syntax->export_sperre = kontext == SYN_KONTEXT_IMPL_MITGLIED ? 1 : 0;
        for (;;)
        {
            if (spf_syn_dateiende(syntax))
            {
                break;
            }
            g32 vorher = syntax->glied_index;
            BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(sp, syntax);
            w32 ist_eingebettet = false;
            if (kontext == SYN_KONTEXT_FELD)
            {
                SPF_glied_t* g0 = spf_syn_glied(syntax, 0);
                if (g0 != NULL && g0->art == SPF_GLIED_BEZEICHNER && !g0->ist_eskapiert &&
                    bis_text_ist_gleich(g0->text, bis_text("mit")) &&
                    !spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1) && !spf_syn_ist(syntax, SPF_GLIED_KOMMA, 1))
                {
                    spf_syn_weiter(syntax, 1);
                    ist_eingebettet = true;
                }
            }
            syntax->deklaration_als_mitglied = kontext == SYN_KONTEXT_FELD || kontext == SYN_KONTEXT_IMPL_MITGLIED;
            SYN_knoten_t* k = spf_syn_deklaration_einlesen(sp, syntax, mit_abschluss);
            if (syntax->glied_index == vorher || k == NULL || k->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
            {
                if (!spf_diagnostik_hat_fehler(syntax->diagnostik))
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(
                        sp, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, k);
                }
                break;
            }
            if (k->deklaration != NULL)
            {
                k->deklaration->ist_eingebettet = ist_eingebettet;
                if (bis_feld_anzahl(marken) > 0)
                {
                    k->deklaration->marken = marken;
                }
            }
            bis_feld_zgr_hinzufügen(sp, erg_knoten, k);
            if (!mehrere_erlaubt)
            {
                break;
            }
            if (kontext == SYN_KONTEXT_PARAMETER)
            {
                if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
                {
                    break;
                }
            }
        }
        spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);
    }
    else
    {
        wb_asb_umbau_diagnose(bank, fehler_spanne, "Dieser Knoten unterstützt keinen Umbau aus Quelltext.");
        bis_speicher_arena_zerstören(&flüchtig);
        return false;
    }

    if (!spf_diagnostik_hat_fehler(*diag) && !spf_syn_dateiende(syntax))
    {
        SPF_glied_t* rest = spf_syn_glied(syntax, 0);
        SPF_fehler_t* f = spf_fehler(sp,
            bis_text("Unerwarteter Quelltext nach dem geparsten Knoten."),
            SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
        spf_diagnostik_melden_fehler(sp, diag, rest->spanne, f);
    }

    bis_speicher_arena_zerstören(&flüchtig);

    if (spf_diagnostik_hat_fehler(*diag))
    {
        wb_asb_diagnostik_ausliefern(bank, diag);
        return false;
    }

    g32 anz = bis_feld_anzahl(*erg_knoten);
    if (anz == 0)
    {
        wb_asb_umbau_diagnose(bank, fehler_spanne, "Quelltext ergab keinen gültigen Syntaxknoten.");
        return false;
    }
    if (!mehrere_erlaubt && anz != 1)
    {
        wb_asb_umbau_diagnose(bank, fehler_spanne, "»Ersetze« erwartet genau einen Syntaxknoten.");
        return false;
    }
    return true;
}

// Findet den Slot von `ziel_eintrag` in seinem Elternteil
static w32
wb_asb_slot_suchen(
    SPF_werkbank_t* bank, const wb_asb_knoten_t* ziel_eintrag, SYN_platz_t* slot_erg)
{
    if (ziel_eintrag == NULL || ziel_eintrag->ist_wurzel || ziel_eintrag->eltern_idx == 0 ||
        ziel_eintrag->eltern_idx > bis_sf_anzahl(&bank->asb_knoten))
    {
        return false;
    }
    wb_asb_knoten_t* eltern = bis_sf_element(&bank->asb_knoten, ziel_eintrag->eltern_idx - 1);
    if (eltern->entfernt)
    {
        return false;
    }
    BIS_Feld(SYN_platz_t) slots = wb_asb_kinder_sammeln(bank->bau_speicher, bank, eltern);
    for (g32 i = 0; i < bis_feld_anzahl(slots); ++i)
    {
        SYN_platz_t* s = bis_feld_zgr_element(slots, i);
        if (s != NULL && (s->kind == ziel_eintrag->knoten ||
            (s->kind != NULL && ziel_eintrag->knoten != NULL && s->kind->id == ziel_eintrag->knoten->id)))
        {
            *slot_erg = *s;
            return true;
        }
    }
    return false;
}

// Prüft ob `kandidat_idx` gleich `vorfahre_idx` oder ein Nachkomme davon ist (Zyklus-Schutz bei Verschiebe)
static w32
wb_asb_ist_nachkomme(SPF_werkbank_t* bank, n64 kandidat_idx, n64 vorfahre_idx)
{
    n64 cur = kandidat_idx;
    g32 schritte = 0;
    while (cur != 0 && cur <= bis_sf_anzahl(&bank->asb_knoten) && schritte < 1024)
    {
        if (cur == vorfahre_idx)
        {
            return true;
        }
        wb_asb_knoten_t* e = bis_sf_element(&bank->asb_knoten, cur - 1);
        cur = e->eltern_idx;
        schritte += 1;
    }
    return false;
}

static w32
wb_asb_kontext_kompatibel(SYN_kontext_e quelle, SYN_kontext_e ziel)
{
    if (quelle == ziel)
    {
        return true;
    }
    w32 q_anw = quelle == SYN_KONTEXT_ANWEISUNG_DATEI || quelle == SYN_KONTEXT_ANWEISUNG_BLOCK;
    w32 z_anw = ziel == SYN_KONTEXT_ANWEISUNG_DATEI || ziel == SYN_KONTEXT_ANWEISUNG_BLOCK;
    return q_anw && z_anw;
}

static w32
wb_asb_ändern_erlaubt(SPF_werkbank_t* bank, const wb_asb_knoten_t* eintrag, wb_asb_datei_t** datei_erg)
{
    SPF_spanne_t spanne = (!eintrag->ist_wurzel && eintrag->knoten != NULL) ? eintrag->knoten->spanne : spf_spanne();
    if (!bank->läuft || eintrag->datei_idx < 0 || (n64)eintrag->datei_idx >= bis_sf_anzahl(&bank->asb_dateien))
    {
        wb_asb_umbau_diagnose(bank, spanne,
            "Ändern des Syntaxbaums ist nur zwischen PhaseBeendet(/Parsen) und Beginn der Semantik erlaubt.");
        return false;
    }
    wb_asb_datei_t* d = bis_sf_element(&bank->asb_dateien, (n64)eintrag->datei_idx);
    if (!d->änderbar)
    {
        wb_asb_umbau_diagnose(bank, spanne,
            "Ändern des Syntaxbaums ist nur zwischen PhaseBeendet(/Parsen) und Beginn der Semantik erlaubt.");
        return false;
    }
    if (datei_erg != NULL)
    {
        *datei_erg = d;
    }
    return true;
}

static w32
wb_asb_ändern_ausführen(
    SPF_werkbank_dienst_t* dienst, SPF_vm_sicht_t* sicht, n64 raw, g32 aktion, n64 text_arg,
    n64* ergebnis, BIS_text_t* fehler)
{
    SPF_werkbank_t* bank = NULL;
    wb_asb_knoten_t* eintrag = NULL;
    n64 idx = 0;
    if (!wb_asb_handle_auflösen(dienst, raw, &bank, &eintrag, &idx, fehler))
    {
        return false;
    }
    *ergebnis = 0;

    // Aktuelle VM-Sicht für re-entrante `/Diagnose`-Rückrufe setzen (oberhalb des aktuellen VM-Stapels!)
    SPF_vm_sicht_t* vorher_sicht = bank->sicht;
    bank->sicht = sicht;

    wb_asb_datei_t* datei = NULL;
    if (!wb_asb_ändern_erlaubt(bank, eintrag, &datei))
    {
        bank->sicht = vorher_sicht;
        return true;
    }
    SPF_spanne_t spanne = (!eintrag->ist_wurzel && eintrag->knoten != NULL) ? eintrag->knoten->spanne : spf_spanne();

    if (eintrag->ist_wurzel)
    {
        wb_asb_umbau_diagnose(bank, spanne, "Der Wurzelknoten einer Datei kann nicht direkt ersetzt, eingefügt oder entfernt werden.");
        bank->sicht = vorher_sicht;
        return true;
    }

    SYN_platz_t slot = {0};
    if (!wb_asb_slot_suchen(bank, eintrag, &slot))
    {
        wb_asb_umbau_diagnose(bank, spanne, "Die Position dieses Knotens im Elternknoten wurde nicht gefunden.");
        bank->sicht = vorher_sicht;
        return true;
    }

    BIS_speicher_t* sp = bank->bau_speicher;

    if (aktion == WB_KNOTEN_AKTION_ENTFERNE)
    {
        if (slot.ist_liste)
        {
            wb_asb_nachkommen_entfernen(bank, eintrag->knoten, true);
            BIS_feld_t neu = bis_feld_zgr(sp, (g32)sizeof(SYN_knoten_t));
            g32 anz = bis_feld_anzahl(*slot.liste);
            for (g32 i = 0; i < anz; ++i)
            {
                if (i == slot.listen_idx) continue;
                SYN_knoten_t* elem = bis_feld_zgr_element(*slot.liste, i);
                bis_feld_zgr_hinzufügen(sp, &neu, elem);
            }
            *slot.liste = neu;
            wb_asb_liste_handles_aktualisieren(bank, slot.liste, eintrag->eltern_idx, slot.kontext);
            *ergebnis = 1;
            bank->sicht = vorher_sicht;
            return true;
        }
        if (slot.optional && slot.einzelfeld != NULL)
        {
            wb_asb_nachkommen_entfernen(bank, eintrag->knoten, true);
            *slot.einzelfeld = NULL;
            *ergebnis = 1;
            bank->sicht = vorher_sicht;
            return true;
        }
        wb_asb_umbau_diagnose(bank, spanne,
            "Dieser Knoten ist ein Pflichtbestandteil seines Elternknotens und kann nicht entfernt werden; nutze »Ersetze«.");
        bank->sicht = vorher_sicht;
        return true;
    }

    BIS_text_t quelltext = sicht->TextLesen(sicht, text_arg);

    if (aktion == WB_KNOTEN_AKTION_ERSETZE)
    {
        BIS_Feld(SYN_knoten_t*) geparst = {0};
        if (!wb_asb_fragment_parsen(bank, datei, slot.kontext, quelltext, false, spanne, &geparst))
        {
            bank->sicht = vorher_sicht;
            return true;
        }
        SYN_knoten_t* neu = bis_feld_zgr_element(geparst, 0);
        // Alte Nachkommen (aber nicht die eigene Kennung) als entfernt markieren
        wb_asb_nachkommen_entfernen(bank, eintrag->knoten, false);
        *eintrag->knoten = *neu;
        eintrag->knoten_id = eintrag->knoten->id;
        wb_asb_id_eintragen(bank, eintrag->knoten_id, idx);
        *ergebnis = 1;
        bank->sicht = vorher_sicht;
        return true;
    }

    if (aktion == WB_KNOTEN_AKTION_FÜGE_DAVOR_EIN || aktion == WB_KNOTEN_AKTION_FÜGE_DANACH_EIN)
    {
        if (!slot.ist_liste || slot.liste == NULL)
        {
            wb_asb_umbau_diagnose(bank, spanne,
                "»FügeDavorEin« und »FügeDanachEin« sind nur an Knoten in einer Liste (z. B. Block, Datei, Argumente, Parameter, Felder) erlaubt.");
            bank->sicht = vorher_sicht;
            return true;
        }
        BIS_Feld(SYN_knoten_t*) geparst = {0};
        if (!wb_asb_fragment_parsen(bank, datei, slot.kontext, quelltext, true, spanne, &geparst))
        {
            bank->sicht = vorher_sicht;
            return true;
        }
        BIS_feld_t neu = bis_feld_zgr(sp, (g32)sizeof(SYN_knoten_t));
        g32 anz = bis_feld_anzahl(*slot.liste);
        g32 p_anz = bis_feld_anzahl(geparst);
        for (g32 i = 0; i < anz; ++i)
        {
            if (aktion == WB_KNOTEN_AKTION_FÜGE_DAVOR_EIN && i == slot.listen_idx)
            {
                for (g32 j = 0; j < p_anz; ++j)
                {
                    bis_feld_zgr_hinzufügen(sp, &neu, bis_feld_zgr_element(geparst, j));
                }
            }
            bis_feld_zgr_hinzufügen(sp, &neu, bis_feld_zgr_element(*slot.liste, i));
            if (aktion == WB_KNOTEN_AKTION_FÜGE_DANACH_EIN && i == slot.listen_idx)
            {
                for (g32 j = 0; j < p_anz; ++j)
                {
                    bis_feld_zgr_hinzufügen(sp, &neu, bis_feld_zgr_element(geparst, j));
                }
            }
        }
        *slot.liste = neu;
        wb_asb_liste_handles_aktualisieren(bank, slot.liste, eintrag->eltern_idx, slot.kontext);
        *ergebnis = 1;
        bank->sicht = vorher_sicht;
        return true;
    }

    wb_asb_umbau_diagnose(bank, spanne, "Unbekannte Syntaxbaum-Aktion.");
    bank->sicht = vorher_sicht;
    return true;
}

static w32
wb_asb_verschiebe_ausführen(
    SPF_werkbank_dienst_t* dienst, SPF_vm_sicht_t* sicht, n64 quelle_raw, n64 ziel_raw,
    n64* ergebnis, BIS_text_t* fehler)
{
    SPF_werkbank_t* q_bank = NULL;
    SPF_werkbank_t* z_bank = NULL;
    wb_asb_knoten_t* q_eintrag = NULL;
    wb_asb_knoten_t* z_eintrag = NULL;
    n64 q_idx = 0, z_idx = 0;
    if (!wb_asb_handle_auflösen(dienst, quelle_raw, &q_bank, &q_eintrag, &q_idx, fehler))
    {
        return false;
    }
    if (!wb_asb_handle_auflösen(dienst, ziel_raw, &z_bank, &z_eintrag, &z_idx, fehler))
    {
        return false;
    }
    *ergebnis = 0;

    // Aktuelle VM-Sicht für re-entrante `/Diagnose`-Rückrufe setzen (oberhalb des aktuellen VM-Stapels!)
    SPF_vm_sicht_t* vorher_sicht = q_bank->sicht;
    q_bank->sicht = sicht;

    SPF_spanne_t spanne = (!q_eintrag->ist_wurzel && q_eintrag->knoten != NULL)
        ? q_eintrag->knoten->spanne : spf_spanne();

    if (q_bank != z_bank)
    {
        wb_asb_umbau_diagnose(q_bank, spanne, "»Verschiebe« erlaubt nur Knoten derselben Werkbank.");
        q_bank->sicht = vorher_sicht;
        return true;
    }
    if (!wb_asb_ändern_erlaubt(q_bank, q_eintrag, NULL) || !wb_asb_ändern_erlaubt(z_bank, z_eintrag, NULL))
    {
        q_bank->sicht = vorher_sicht;
        return true;
    }
    if (q_eintrag->ist_wurzel)
    {
        wb_asb_umbau_diagnose(q_bank, spanne, "Der Wurzelknoten einer Datei kann nicht verschoben werden.");
        q_bank->sicht = vorher_sicht;
        return true;
    }
    if (q_idx == z_idx)
    {
        *ergebnis = 1;
        q_bank->sicht = vorher_sicht;
        return true;
    }
    if (wb_asb_ist_nachkomme(q_bank, z_idx, q_idx))
    {
        wb_asb_umbau_diagnose(q_bank, spanne, "Ein Knoten kann nicht in sich selbst oder einen seiner Nachkommen verschoben werden.");
        q_bank->sicht = vorher_sicht;
        return true;
    }

    SYN_platz_t q_slot = {0};
    if (!wb_asb_slot_suchen(q_bank, q_eintrag, &q_slot) || !q_slot.ist_liste || q_slot.liste == NULL)
    {
        wb_asb_umbau_diagnose(q_bank, spanne, "Nur Knoten in einer Liste können verschoben werden.");
        q_bank->sicht = vorher_sicht;
        return true;
    }

    // Ziel bestimmen: Container (/Datei oder AnweisungBlock) -> ans Ende anhängen; sonst vor `ziel` einfügen
    BIS_feld_t* ziel_liste = NULL;
    g32 ziel_pos = -1; // -1 = ans Ende
    n64 neues_eltern_idx = 0;
    SYN_kontext_e ziel_kontext = SYN_KONTEXT_KEINER;

    if (z_eintrag->ist_wurzel)
    {
        wb_asb_datei_t* zd = bis_sf_element(&z_bank->asb_dateien, (n64)z_eintrag->datei_idx);
        ziel_liste = zd->asb != NULL ? &zd->asb->anweisungen : NULL;
        ziel_pos = -1;
        neues_eltern_idx = z_idx;
        ziel_kontext = SYN_KONTEXT_ANWEISUNG_DATEI;
    }
    else if (z_eintrag->knoten != NULL && z_eintrag->knoten->art == AST_KNOTEN_ANWEISUNG_BLOCK &&
             z_eintrag->knoten->anweisung != NULL)
    {
        ziel_liste = &z_eintrag->knoten->anweisung->block.anweisungen;
        ziel_pos = -1;
        neues_eltern_idx = z_idx;
        ziel_kontext = SYN_KONTEXT_ANWEISUNG_BLOCK;
    }
    else
    {
        SYN_platz_t z_slot = {0};
        if (!wb_asb_slot_suchen(z_bank, z_eintrag, &z_slot) || !z_slot.ist_liste || z_slot.liste == NULL)
        {
            wb_asb_umbau_diagnose(q_bank, spanne, "Das Ziel von »Verschiebe« muss ein Block, eine Datei oder ein Listen-Knoten sein.");
            q_bank->sicht = vorher_sicht;
            return true;
        }
        ziel_liste = z_slot.liste;
        ziel_pos = z_slot.listen_idx;
        neues_eltern_idx = z_eintrag->eltern_idx;
        ziel_kontext = z_slot.kontext;
    }

    if (ziel_liste == NULL || !wb_asb_kontext_kompatibel(q_slot.kontext, ziel_kontext))
    {
        wb_asb_umbau_diagnose(q_bank, spanne, "Quelle und Ziel von »Verschiebe« passen syntaktisch nicht zueinander.");
        q_bank->sicht = vorher_sicht;
        return true;
    }

    BIS_speicher_t* sp = q_bank->bau_speicher;
    SYN_knoten_t kopie = *q_eintrag->knoten;

    if (q_slot.liste == ziel_liste)
    {
        BIS_feld_t neu = bis_feld_zgr(sp, (g32)sizeof(SYN_knoten_t));
        g32 anz = bis_feld_anzahl(*ziel_liste);
        for (g32 i = 0; i < anz; ++i)
        {
            if (i == ziel_pos)
            {
                bis_feld_zgr_hinzufügen(sp, &neu, &kopie);
            }
            if (i == q_slot.listen_idx)
            {
                continue;
            }
            bis_feld_zgr_hinzufügen(sp, &neu, bis_feld_zgr_element(*ziel_liste, i));
        }
        if (ziel_pos < 0 || ziel_pos >= anz)
        {
            bis_feld_zgr_hinzufügen(sp, &neu, &kopie);
        }
        *ziel_liste = neu;
        q_eintrag->eltern_idx = neues_eltern_idx;
        q_eintrag->rolle = (g32)ziel_kontext;
        wb_asb_liste_handles_aktualisieren(q_bank, ziel_liste, neues_eltern_idx, ziel_kontext);
    }
    else
    {
        // Aus Quell-Liste aushängen
        BIS_feld_t q_neu = bis_feld_zgr(sp, (g32)sizeof(SYN_knoten_t));
        g32 q_anz = bis_feld_anzahl(*q_slot.liste);
        for (g32 i = 0; i < q_anz; ++i)
        {
            if (i == q_slot.listen_idx) continue;
            bis_feld_zgr_hinzufügen(sp, &q_neu, bis_feld_zgr_element(*q_slot.liste, i));
        }
        *q_slot.liste = q_neu;
        wb_asb_liste_handles_aktualisieren(q_bank, q_slot.liste, q_eintrag->eltern_idx, q_slot.kontext);

        // In Ziel-Liste einfügen
        BIS_feld_t z_neu = bis_feld_zgr(sp, (g32)sizeof(SYN_knoten_t));
        g32 z_anz = bis_feld_anzahl(*ziel_liste);
        for (g32 i = 0; i < z_anz; ++i)
        {
            if (i == ziel_pos)
            {
                bis_feld_zgr_hinzufügen(sp, &z_neu, &kopie);
            }
            bis_feld_zgr_hinzufügen(sp, &z_neu, bis_feld_zgr_element(*ziel_liste, i));
        }
        if (ziel_pos < 0 || ziel_pos >= z_anz)
        {
            bis_feld_zgr_hinzufügen(sp, &z_neu, &kopie);
        }
        *ziel_liste = z_neu;
        q_eintrag->eltern_idx = neues_eltern_idx;
        q_eintrag->datei_idx = z_eintrag->datei_idx;
        q_eintrag->rolle = (g32)ziel_kontext;
        wb_asb_liste_handles_aktualisieren(q_bank, ziel_liste, neues_eltern_idx, ziel_kontext);
    }

    *ergebnis = 1;
    q_bank->sicht = vorher_sicht;
    return true;
}

// Dispatcht alle `SPF_WERKBANK_KNOTEN_*`-Rufe (argumente[0] ist eine gepackte `Knotenkennung`)
static w32
wb_asb_knoten_ruf(
    SPF_werkbank_dienst_t* dienst, SPF_vm_sicht_t* sicht, g32 ruf, const n64* argumente,
    n64* ergebnis, BIS_text_t* fehler)
{
    if (ruf == SPF_WERKBANK_KNOTEN_ÄNDERN)
    {
        return wb_asb_ändern_ausführen(
            dienst, sicht, argumente[0], (g32)argumente[1], argumente[2], ergebnis, fehler);
    }
    if (ruf == SPF_WERKBANK_KNOTEN_VERSCHIEBE)
    {
        return wb_asb_verschiebe_ausführen(dienst, sicht, argumente[0], argumente[1], ergebnis, fehler);
    }

    SPF_werkbank_t* bank = NULL;
    wb_asb_knoten_t* eintrag = NULL;
    n64 idx = 0;
    if (!wb_asb_handle_auflösen(dienst, argumente[0], &bank, &eintrag, &idx, fehler))
    {
        return false;
    }

    if (ruf == SPF_WERKBANK_KNOTEN_TEXT)
    {
        g32 feld = (g32)argumente[1];
        BIS_text_t text = bis_text("");
        if (feld == SPF_KNOTEN_TEXT_QUELLTEXT)
        {
            text = wb_asb_knoten_quelltext(bank, eintrag);
        }
        else if (feld == SPF_KNOTEN_TEXT_NAME)
        {
            text = wb_asb_knoten_name(bank, eintrag);
        }
        else if (feld == SPF_KNOTEN_TEXT_DATEI)
        {
            text = wb_asb_knoten_ort(bank, eintrag).datei;
        }
        else if (feld == SPF_KNOTEN_TEXT_ZEICHEN)
        {
            text = syn_knoten_zeichen(eintrag->knoten);
        }
        if (!wb_asb_vm_text(bank, sicht, text, ergebnis))
        {
            *fehler = bis_text("Werkbank: Speicher für Syntaxbaum-Texte ist erschöpft");
            return false;
        }
        return true;
    }

    if (ruf == SPF_WERKBANK_KNOTEN_CODE)
    {
        BIS_text_t code = bis_text("");
        if (eintrag->ist_wurzel)
        {
            code = wb_selbst_verbinden(bank->bau_speicher, "", wb_asb_knoten_quelltext(bank, eintrag), "\n", bis_text(""));
        }
        else
        {
            const wb_asb_knoten_t* eltern = eintrag->eltern_idx != 0
                ? bis_sf_element(&bank->asb_knoten, eintrag->eltern_idx - 1) : NULL;
            code = spf_syn_knoten_code(
                bank->bau_speicher, eintrag->knoten, eltern != NULL ? eltern->knoten : NULL, (SYN_kontext_e)eintrag->rolle);
        }
        // Anders als die Texte der Knoten gilt Code über »Zerstöre« hinaus
        if (!sicht->TextAnlegen(sicht, code, ergebnis))
        {
            *fehler = bis_text("Werkbank: der Platz für Code ist erschöpft");
            return false;
        }
        return true;
    }

    if (ruf == SPF_WERKBANK_KNOTEN_ZAHL)
    {
        g32 feld = (g32)argumente[1];
        switch (feld)
        {
            case SPF_KNOTEN_ZAHL_ELTERN:
                *ergebnis = eintrag->eltern_idx != 0
                    ? wb_asb_handle_packen(bank->kennung, eintrag->eltern_idx) : 0;
                return true;
            case SPF_KNOTEN_ZAHL_ART:
                *ergebnis = (n64)syn_knotenart_nummer(
                    eintrag->ist_wurzel ? AST_KNOTEN_DATEI : eintrag->knoten->art);
                return true;
            case SPF_KNOTEN_ZAHL_HAT_TYP:
                *ergebnis = wb_asb_symbol_ermitteln(bank, sicht, eintrag, WB_KNOTEN_SYMBOL_TYP) != 0 ? 1 : 0;
                return true;
            case SPF_KNOTEN_ZAHL_HAT_BEZUG:
                *ergebnis = wb_asb_symbol_ermitteln(bank, sicht, eintrag, WB_KNOTEN_SYMBOL_BEZUG) != 0 ? 1 : 0;
                return true;
            default:
            {
                SYN_ort_t ort = wb_asb_knoten_ort(bank, eintrag);
                *ergebnis = (n64)syn_ort_zahl(&ort, feld);
                return true;
            }
        }
    }

    if (ruf == SPF_WERKBANK_KNOTEN_KINDER)
    {
        BIS_speicher_t* sp = bank->bau_speicher;
        BIS_Feld(SYN_platz_t) slots = wb_asb_kinder_sammeln(sp, bank, eintrag);
        g32 anzahl = bis_feld_anzahl(slots);
        n64* handles = NULL;
        if (anzahl > 0)
        {
            handles = sp->Anfordern(sp, (g64)anzahl * (g64)sizeof(n64));
            for (g32 i = 0; i < anzahl; ++i)
            {
                SYN_platz_t* s = bis_feld_zgr_element(slots, i);
                n64 k_idx = wb_asb_knoten_registrieren(bank, eintrag->datei_idx, s->kind, idx, s->kontext);
                handles[i] = wb_asb_handle_packen(bank->kennung, k_idx);
            }
        }
        if (!wb_selbst_sicht_ergebnis(bank, sicht, handles, anzahl, ergebnis))
        {
            *fehler = bis_text("Werkbank: Speicher für Syntaxbaum-Kinder ist erschöpft");
            return false;
        }
        return true;
    }

    if (ruf == SPF_WERKBANK_KNOTEN_SYMBOL)
    {
        n64 adr = wb_asb_symbol_ermitteln(bank, sicht, eintrag, (g32)argumente[1]);
        if (adr == 0)
        {
            *fehler = bis_text("Werkbank: Knoten hat kein Symbol für diese Abfrage");
            return false;
        }
        *ergebnis = adr;
        return true;
    }

    *fehler = bis_text("VM: Unbekannter Syntaxbaum-Ruf in den Ersteller");
    return false;
}

static w32
wb_asb_wurzelknoten_abfragen(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, n64 datei_arg, n64* ergebnis)
{
    BIS_text_t datei = sicht->TextLesen(sicht, datei_arg);
    wb_asb_datei_t* d = wb_asb_datei_suchen(bank, datei);
    if (d == NULL || d->wurzel_idx == 0)
    {
        *ergebnis = 0;
        return true;
    }
    *ergebnis = wb_asb_handle_packen(bank->kennung, d->wurzel_idx);
    return true;
}

// Der Weg von einem Knoten hinab zur Routine `dekl`: Ihr Baum kann inzwischen ein Klon sein, darum zählt die Stelle im
// Quelltext. Ohne `überall` geht es nur durch Knoten, die diese Stelle enthalten
static w32
wb_asb_weg_suchen(
    BIS_speicher_t* sp, SPF_werkbank_t* bank, const wb_asb_knoten_t* von, const SYN_knoten_t* dekl, w32 überall,
    g32 tiefe, BIS_Feld(SYN_platz_t)* weg)
{
    const SPF_stelle_t* ziel = &dekl->spanne.von;
    BIS_Feld(SYN_platz_t) kinder = wb_asb_kinder_sammeln(sp, bank, von);
    for (g32 i = 0; tiefe < 256 && i < bis_feld_anzahl(kinder); ++i)
    {
        SYN_platz_t* p = bis_feld_zgr_element(kinder, i);
        const SPF_spanne_t* s = &p->kind->spanne;
        w32 gleiche_datei = bis_text_ist_gleich(spf_stelle_datei(&s->von), spf_stelle_datei(ziel));
        w32 gefunden = p->kind->art == AST_KNOTEN_DEKLARATION_ROUTINE && gleiche_datei && s->von.versatz == ziel->versatz;
        w32 enthält = gleiche_datei && s->von.versatz <= ziel->versatz && s->bis.versatz > ziel->versatz;
        if (!gefunden && !enthält && !überall)
        {
            continue;
        }
        g32 bisher = bis_feld_anzahl(*weg);
        bis_feld_zgr_hinzufügen(sp, weg, p);
        wb_asb_knoten_t kind = { .datei_idx = von->datei_idx, .knoten = p->kind };
        if (gefunden || wb_asb_weg_suchen(sp, bank, &kind, dekl, überall, tiefe + 1, weg))
        {
            return true;
        }
        bis_feld_kürzen(weg, bisher);
    }
    return false;
}

// Beantwortet SPF_WERKBANK_SYMBOL_RUMPF für das Symbol an `adresse`: 0, wenn dazu kein Rumpf geschrieben steht
static w32
wb_asb_rumpf_abfragen(SPF_werkbank_dienst_t* dienst, n64 adresse, n64* ergebnis, BIS_text_t* fehler)
{
    char puffer[32];
    BIS_text_t schlüssel = wb_selbst_adresse_schlüssel(puffer, adresse);
    SPF_werkbank_t* bank = NULL;
    const wb_symbol_eintrag_t* symbol = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&dienst->bänke) && symbol == NULL; ++i)
    {
        bank = bis_sf_wert(&dienst->bänke, i);
        symbol = bank != NULL ? bis_tabelle_suchen(bank->symbole_nach_adresse, schlüssel) : NULL;
    }
    if (symbol == NULL)
    {
        *fehler = bis_text(SPF_MELDUNG_SYMBOL_UNBEKANNT);
        return false;
    }
    *ergebnis = 0;
    const SYN_knoten_t* dekl = symbol->dekl;
    if (spf_syn_routine_rumpf(dekl) == NULL)
    {
        return true;
    }

    BIS_speicher_t* sp = bank->bau_speicher;
    BIS_Feld(SYN_platz_t) weg = bis_feld_zgr(sp, (g32)sizeof(SYN_platz_t));
    BIS_text_t quelle = spf_stelle_datei(&dekl->spanne.von);
    wb_asb_datei_t* datei = quelle.größe > 0 ? wb_asb_datei_suchen(bank, quelle) : NULL;
    n64 idx = datei != NULL ? datei->wurzel_idx : 0;
    w32 gefunden = idx != 0 &&
        wb_asb_weg_suchen(sp, bank, bis_sf_element(&bank->asb_knoten, idx - 1), dekl, false, 0, &weg);
    // Text aus `#einfügen` hat keine eigene Datei
    for (n64 i = 0; datei == NULL && !gefunden && i < bis_sf_anzahl(&bank->asb_dateien); ++i)
    {
        idx = ((wb_asb_datei_t*)bis_sf_element(&bank->asb_dateien, i))->wurzel_idx;
        gefunden = idx != 0 &&
            wb_asb_weg_suchen(sp, bank, bis_sf_element(&bank->asb_knoten, idx - 1), dekl, true, 0, &weg);
    }
    if (!gefunden)
    {
        return true;
    }

    // Weiter bis zum Rumpf und dabei alle Knoten des Wegs aufnehmen, damit `Eltern()` ihn zurückgehen kann
    g32 datei_idx = ((wb_asb_knoten_t*)bis_sf_element(&bank->asb_knoten, idx - 1))->datei_idx;
    for (g32 i = 0; i < bis_feld_anzahl(weg); ++i)
    {
        const SYN_platz_t* p = bis_feld_zgr_element(weg, i);
        idx = wb_asb_knoten_registrieren(bank, datei_idx, p->kind, idx, p->kontext);
    }
    SYN_knoten_t* routine = ((SYN_platz_t*)bis_feld_zgr_element(weg, bis_feld_anzahl(weg) - 1))->kind;
    SYN_knoten_t* rumpf = spf_syn_routine_rumpf(routine);
    if (rumpf == NULL)
    {
        return true;
    }
    idx = wb_asb_knoten_registrieren(bank, datei_idx, routine->deklaration->routine.ausdruck, idx, SYN_KONTEXT_AUSDRUCK);
    idx = wb_asb_knoten_registrieren(bank, datei_idx, rumpf, idx, SYN_KONTEXT_ANWEISUNG_BLOCK);
    // Um den Rumpf der Startroutine legt die Semantik einen Block, in dem davor die globalen Anweisungen stehen
    g32 anzahl = rumpf->art == AST_KNOTEN_ANWEISUNG_BLOCK ? bis_feld_anzahl(rumpf->anweisung->block.anweisungen) : 0;
    SYN_knoten_t* letzte = anzahl > 0 ? bis_feld_zgr_element(rumpf->anweisung->block.anweisungen, anzahl - 1) : NULL;
    if (letzte != NULL && letzte->art == AST_KNOTEN_ANWEISUNG_BLOCK &&
        letzte->spanne.von.versatz == rumpf->spanne.von.versatz)
    {
        idx = wb_asb_knoten_registrieren(bank, datei_idx, letzte, idx, SYN_KONTEXT_ANWEISUNG_BLOCK);
    }
    *ergebnis = wb_asb_handle_packen(bank->kennung, idx);
    return true;
}
