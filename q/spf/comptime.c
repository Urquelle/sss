#include "spf/comptime.h"

#include "bis/segment_feld.h"
#include "bis/wert.h"
#include "spf/fehler.h"
#include "spf/senker.h"
#include "spf/vm.h"

#include <stdio.h>
#include <string.h>

typedef BIS_SegmentFeld(SYN_knoten_t*) SPF_comptime_liste_t;

// Ein »#!« in einer Ausprägung: Alle teilen sich die Stelle im Quelltext, der Name der Routine unterscheidet sie
typedef struct SPF_comptime_herkunft_t
{
    const SYN_knoten_t* knoten;
    BIS_text_t routine;
} SPF_comptime_herkunft_t;

typedef BIS_SegmentFeld(SPF_comptime_herkunft_t) SPF_comptime_herkünfte_t;

static void comptime_knoten_sammeln(BIS_speicher_t* speicher, SYN_knoten_t* knoten, SPF_comptime_liste_t* liste);

static w32
comptime_ohne_ergebnis(const SYN_knoten_t* k)
{
    return k->datentyp != NULL && k->datentyp->art == SPF_DATENTYP_ART_EINHEIT;
}

static void
comptime_routine_teile_sammeln(BIS_speicher_t* speicher, SYN_ausdruck_t* e, SPF_comptime_liste_t* liste);

static void
comptime_feld_sammeln(BIS_speicher_t* speicher, BIS_feld_t feld, SPF_comptime_liste_t* liste)
{
    g32 anz = bis_feld_anzahl(feld);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(feld, i);
        comptime_knoten_sammeln(speicher, k, liste);
    }
}

static void
comptime_knoten_sammeln(BIS_speicher_t* speicher, SYN_knoten_t* knoten, SPF_comptime_liste_t* liste)
{
    if (knoten == NULL)
    {
        return;
    }

    switch (knoten->kategorie)
    {
        case AST_KNOTEN_KATEGORIE_ANWEISUNG:
        {
            if (knoten->anweisung == NULL) return;
            SYN_anweisung_t* a = knoten->anweisung;
            switch (knoten->art)
            {
                case AST_KNOTEN_ANWEISUNG_BLOCK:
                    comptime_feld_sammeln(speicher, a->block.anweisungen, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_DEKLARATION:
                    comptime_knoten_sammeln(speicher, a->deklaration.deklaration, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
                    comptime_knoten_sammeln(speicher, a->zuweisung.links, liste);
                    comptime_knoten_sammeln(speicher, a->zuweisung.rechts, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_WENN:
                    comptime_knoten_sammeln(speicher, a->wenn.bedingung, liste);
                    comptime_knoten_sammeln(speicher, a->wenn.rumpf, liste);
                    comptime_knoten_sammeln(speicher, a->wenn.alternative, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_FÜR:
                    comptime_knoten_sammeln(speicher, a->für.bedingung, liste);
                    comptime_knoten_sammeln(speicher, a->für.rumpf, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_SOLANGE:
                    comptime_knoten_sammeln(speicher, a->solange.bedingung, liste);
                    comptime_knoten_sammeln(speicher, a->solange.rumpf, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_WEICHE:
                {
                    comptime_knoten_sammeln(speicher, a->weiche.ausdruck, liste);
                    g32 m_anz = bis_feld_anzahl(a->weiche.muster);
                    for (g32 i = 0; i < m_anz; ++i)
                    {
                        SYN_muster_t* m = bis_feld_zgr_element(a->weiche.muster, i);
                        if (m != NULL)
                        {
                            comptime_knoten_sammeln(speicher, m->wächter, liste);
                            comptime_knoten_sammeln(speicher, m->anweisung, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_ANWEISUNG_WERT:
                    comptime_knoten_sammeln(speicher, a->wert.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_RES:
                {
                    comptime_knoten_sammeln(speicher, a->res.ausdruck, liste);
                    g32 e_anz = bis_feld_anzahl(a->res.einträge);
                    for (g32 i = 0; i < e_anz; ++i)
                    {
                        SYN_ergo_eintrag_t* e = bis_feld_zgr_element(a->res.einträge, i);
                        if (e != NULL)
                        {
                            comptime_knoten_sammeln(speicher, e->ausdruck, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
                    for (g32 i = 0; i < bis_feld_anzahl(a->mehrfach_bindung.ziele); ++i)
                    {
                        SYN_bindung_ziel_t* z = bis_feld_zgr_element(a->mehrfach_bindung.ziele, i);
                        comptime_knoten_sammeln(speicher, z->ort, liste);
                    }
                    comptime_knoten_sammeln(speicher, a->mehrfach_bindung.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
                    comptime_knoten_sammeln(speicher, a->ausdruck.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_AUSGABE:
                    comptime_knoten_sammeln(speicher, a->ausgabe.ausdruck, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_ANNAHME:
                    comptime_knoten_sammeln(speicher, a->annahme.bedingung, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_MIT:
                    comptime_knoten_sammeln(speicher, a->mit.ziel, liste);
                    comptime_knoten_sammeln(speicher, a->mit.versteckte_deklaration, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_FINAL:
                    comptime_knoten_sammeln(speicher, a->final.anweisung, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
                    comptime_knoten_sammeln(speicher, a->schiebe_umgebung.ausdruck, liste);
                    comptime_knoten_sammeln(speicher, a->schiebe_umgebung.rumpf, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_ERWEITERUNG:
                    comptime_feld_sammeln(speicher, a->eigener->kinder, liste);
                    break;
                case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
                    comptime_knoten_sammeln(speicher, a->mit_rahmen.spezifizierung, liste);
                    comptime_knoten_sammeln(speicher, a->mit_rahmen.ausdruck, liste);
                    comptime_knoten_sammeln(speicher, a->mit_rahmen.rumpf, liste);
                    break;
                default:
                    break;
            }
        } break;

        case AST_KNOTEN_KATEGORIE_DEKLARATION:
        {
            if (knoten->deklaration == NULL) return;
            SYN_deklaration_t* d = knoten->deklaration;
            // `Name || …` wertet die Auflösung aus (spf/bedingt.c)
            if (knoten->art == AST_KNOTEN_DEKLARATION_KONSTANTE) return;
            comptime_knoten_sammeln(speicher, d->spezifizierung, liste);
            comptime_knoten_sammeln(speicher, d->initialisierung, liste);
            if (knoten->art == AST_KNOTEN_DEKLARATION_ROUTINE)
            {
                comptime_knoten_sammeln(speicher, d->routine.ausdruck, liste);
            }
            if (knoten->art == AST_KNOTEN_DEKLARATION_SCHABLONE && bis_feld_anzahl(d->generik_parameter) == 0)
            {
                comptime_feld_sammeln(speicher, d->schablone.eigenschaften, liste);
            }
            if (knoten->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG)
            {
                comptime_feld_sammeln(speicher, d->vereinigung.eigenschaften, liste);
            }
            if (knoten->art == AST_KNOTEN_DEKLARATION_IMPL && bis_feld_anzahl(d->generik_parameter) == 0)
            {
                comptime_feld_sammeln(speicher, d->impl.assoziierte_konstanten, liste);
                comptime_feld_sammeln(speicher, d->impl.methoden, liste);
            }
        } break;

        case AST_KNOTEN_KATEGORIE_AUSDRUCK:
        {
            if (knoten->ausdruck == NULL) return;
            SYN_ausdruck_t* e = knoten->ausdruck;
            switch (knoten->art)
            {
                case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
                    // Post-Order: innere #! vor aeusserem #! aufloesen
                    comptime_knoten_sammeln(speicher, e->ausführen.ausdruck, liste);
                    bis_sf_hinzufügen(speicher, liste, knoten);
                    break;
                case AST_KNOTEN_AUSDRUCK_BINÄR:
                    comptime_knoten_sammeln(speicher, e->binär.links, liste);
                    comptime_knoten_sammeln(speicher, e->binär.rechts, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_UNÄR:
                    comptime_knoten_sammeln(speicher, e->unär.ausdruck, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_KLAMMER:
                    comptime_knoten_sammeln(speicher, e->klammer.ausdruck, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_INDEX:
                    comptime_knoten_sammeln(speicher, e->index.basis, liste);
                    comptime_knoten_sammeln(speicher, e->index.index, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
                    comptime_knoten_sammeln(speicher, e->eigenschaft.basis, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
                    comptime_knoten_sammeln(speicher, e->variante_konstrukt.kompositum, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_VARIADISCH:
                    comptime_feld_sammeln(speicher, e->variadisch.elemente, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_ERWEITERUNG:
                    comptime_feld_sammeln(speicher, e->eigener->kinder, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
                    comptime_knoten_sammeln(speicher, e->oder_ergo.ausdruck, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_WEICHE:
                {
                    comptime_knoten_sammeln(speicher, e->weiche.ausdruck, liste);
                    g32 m_anz = bis_feld_anzahl(e->weiche.muster);
                    for (g32 i = 0; i < m_anz; ++i)
                    {
                        SYN_muster_t* m = bis_feld_zgr_element(e->weiche.muster, i);
                        if (m != NULL)
                        {
                            comptime_knoten_sammeln(speicher, m->wächter, liste);
                            comptime_knoten_sammeln(speicher, m->anweisung, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_AUSDRUCK_AUFRUF:
                    comptime_knoten_sammeln(speicher, e->aufruf.basis, liste);
                    comptime_feld_sammeln(speicher, e->aufruf.argumente, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_CODE:
                    for (g32 i = 0; i < bis_feld_anzahl(e->code->lücken); ++i)
                    {
                        const SYN_code_lücke_t* l = bis_feld_zgr_element(e->code->lücken, i);
                        comptime_knoten_sammeln(speicher, l->ausdruck, liste);
                    }
                    break;
                case AST_KNOTEN_AUSDRUCK_REIHE:
                    comptime_knoten_sammeln(speicher, e->reihe.min, liste);
                    comptime_knoten_sammeln(speicher, e->reihe.max, liste);
                    break;
                case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
                {
                    g32 k_anz = bis_feld_anzahl(e->kompositum.eigenschaften);
                    for (g32 i = 0; i < k_anz; ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* ke =
                            bis_feld_zgr_element(e->kompositum.eigenschaften, i);
                        if (ke != NULL)
                        {
                            comptime_knoten_sammeln(speicher, ke->ausdruck, liste);
                        }
                    }
                } break;
                case AST_KNOTEN_AUSDRUCK_ROUTINE:
                    // Eine Vorlage läuft nie selbst, nur ihre Ausprägungen; ihr Rumpf hat keine Typen
                    if (bis_feld_anzahl(e->routine.generik_parameter) == 0)
                    {
                        comptime_routine_teile_sammeln(speicher, e, liste);
                    }
                    break;
                default:
                    break;
            }
        } break;

        default:
            break;
    }
}

typedef BIS_SegmentFeld(SYN_konstante_t) SPF_comptime_konstanten_t;

typedef struct
{
    BIS_speicher_t* speicher;
    const SPF_backend_ergebnis_t* erg;
    n64 größe;
    SPF_senker_t* senker; // kennt die Tabellen der Selbstwahrnehmung
    const void* artefakt; // SPF_vm_programm_t
    SPF_comptime_konstanten_t konstanten;
} SPF_comptime_leser_t;

// Zusammengesetzte Werte liegen im Speicher; alle anderen stehen direkt im Ergebnisregister
static w32
comptime_ist_zusammengesetzt(SEM_datentyp_t* dt)
{
    return dt != NULL &&
        (dt->art == SPF_DATENTYP_ART_SCHABLONE ||
         dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
         dt->art == SPF_DATENTYP_ART_FELD ||
         (dt->art == SPF_DATENTYP_ART_BÜNDEL && dt->größe == 32) ||
         (dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.hat_payload));
}

// Bytes des Text-Verbunds bei `versatz` im Ergebnis aus dem Speicher des Laufs kopieren
static w32
comptime_text_kopieren(
    BIS_speicher_t* speicher, const SPF_backend_ergebnis_t* erg, n64 versatz, n64 größe, BIS_text_t* text)
{
    if (erg->ergebnis_speicher == NULL || versatz + 16 > größe)
    {
        return false;
    }
    n64 werte[2]; // daten, länge
    memcpy(werte, erg->ergebnis_speicher + versatz, sizeof(werte));
    n64 länge = werte[1];
    if (länge > 0x7FFFFFFF)
    {
        return false;
    }
    if (länge > 0 && erg->vm_speicher_größe != 0)
    {
        n64 ab = werte[0] - (n64)(uintptr_t)erg->vm_speicher;
        if (länge > erg->vm_speicher_größe || ab > erg->vm_speicher_größe - länge)
        {
            return false;
        }
    }
    else if (länge > 0 && werte[0] == 0)
    {
        return false;
    }
    char* kopie = (char*)speicher->Anfordern(speicher, (g64)länge + 1);
    if (länge > 0)
    {
        memcpy(kopie, (const void*)(uintptr_t)werte[0], (size_t)länge);
    }
    kopie[länge] = '\0';
    *text = (BIS_text_t){ .daten = kopie, .größe = (g32)länge, .länge = (g32)länge };
    return true;
}

static w32 comptime_wert_lesen(SPF_comptime_leser_t* l, SEM_datentyp_t* dt, g64 versatz);

static w32
comptime_skalar_lesen(SPF_comptime_leser_t* l, SPF_ir_typ_e typ, g64 versatz)
{
    g64 breite = spf_ir_typ_byte_größe(typ);
    if (breite <= 0 || breite > 16 || versatz < 0 || (n64)(versatz + breite) > l->größe)
    {
        return false;
    }

    const n8* quelle = l->erg->ergebnis_speicher + versatz;
    SYN_konstante_t k = { .versatz = versatz, .ir_typ = (g32)typ };
    if (spf_ir_typ_ist_dezimal(typ))
    {
        if (breite == 4)
        {
            d32 v;
            memcpy(&v, quelle, 4);
            k.dezimal = (d64)v;
        }
        else
        {
            memcpy(&k.dezimal, quelle, 8);
        }
    }
    else
    {
        // Bitmuster übernehmen; die Konstante wird in derselben Breite zurückgeschrieben
        memcpy(&k.ganz, quelle, (size_t)(breite > 8 ? 8 : breite));
        if (breite == 16)
        {
            memcpy(&k.hoch, quelle + 8, 8);
        }
    }

    bis_sf_hinzufügen(l->speicher, &l->konstanten, k);
    return true;
}

// Ein `*Selbst/Symbol` im Ergebnis eines `#anpassen`; andere Zeiger lässt die Semantik nicht zu. In `ganz` steht der
// beschriebene Typ (SEM_datentyp_t*), 0 bei Routinen und Modulen
static w32
comptime_typ_lesen(SPF_comptime_leser_t* l, g64 versatz)
{
    if (l->erg->vm_speicher == NULL || versatz < 0 || (n64)versatz + 8 > l->größe)
    {
        return false;
    }
    n64 adresse;
    memcpy(&adresse, l->erg->ergebnis_speicher + versatz, sizeof(adresse));
    const SPF_vm_programm_t* programm = l->artefakt;
    for (n64 i = 0; i < bis_sf_anzahl(&l->senker->selbst); ++i)
    {
        const SPF_senker_selbst_t* e = bis_sf_element(&l->senker->selbst, i);
        n64 global = bis_sf_wert(&programm->global_versätze, (n64)e->global_id);
        if (vm_adresse(l->erg->vm_speicher, global) == adresse)
        {
            SYN_konstante_t k = {
                .versatz = versatz, .ir_typ = (g32)SPF_IR_TYP_ZEIGER, .ganz = (g64)(uintptr_t)e->typ };
            bis_sf_hinzufügen(l->speicher, &l->konstanten, k);
            return true;
        }
    }
    return false;
}

static w32
comptime_schablone_lesen(SPF_comptime_leser_t* l, SEM_datentyp_t* dt, g64 versatz)
{
    g32 anzahl = bis_feld_anzahl(dt->schablone.eigenschaften);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e =
            bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        if (e == NULL || !comptime_wert_lesen(l, e->datentyp, versatz + e->versatz))
        {
            return false;
        }
    }
    return true;
}

// Marke schreiben und nur die Nutzdaten der aktiven Variante übernehmen
static w32
comptime_variante_lesen(SPF_comptime_leser_t* l, SEM_datentyp_t* dt, g64 versatz)
{
    SPF_ir_typ_e tag_typ = dt->variante.tag_typ != NULL
        ? spf_ir_typ_von_datentyp(dt->variante.tag_typ) : SPF_IR_TYP_G32;
    if (!comptime_skalar_lesen(l, tag_typ, versatz))
    {
        return false;
    }

    g64 tag_breite = spf_ir_typ_byte_größe(tag_typ);
    g64 gelesen = bis_sf_wert(&l->konstanten, bis_sf_anzahl(&l->konstanten) - 1).ganz;
    n64 maske = tag_breite >= 8 ? ~0ULL : ((1ULL << (tag_breite * 8)) - 1);
    g64 nutzdaten = versatz + dt->variante.payload_versatz;

    g32 anzahl = bis_feld_anzahl(dt->variante.einträge);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
        if (((n64)e->tag & maske) != ((n64)gelesen & maske))
        {
            continue;
        }
        if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
        {
            return comptime_wert_lesen(l, e->einzel_typ, nutzdaten);
        }
        if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
        {
            g32 t_anz = bis_feld_anzahl(e->tupel_typen);
            for (g32 k = 0; k < t_anz; ++k)
            {
                SEM_datentyp_t* t_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k);
                g64 t_versatz = *(g64*)bis_feld_zgr_element(e->tupel_versätze, k);
                if (!comptime_wert_lesen(l, t_dt, nutzdaten + t_versatz))
                {
                    return false;
                }
            }
            return true;
        }
        if (e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL)
        {
            return comptime_schablone_lesen(l, e->felder_schablone, nutzdaten);
        }
        return true;
    }
    return false;
}

static w32
comptime_wert_lesen(SPF_comptime_leser_t* l, SEM_datentyp_t* dt, g64 versatz)
{
    if (dt == NULL)
    {
        return false;
    }
    // Einheit belegt keinen Speicher: nichts zu lesen
    if (dt->art == SPF_DATENTYP_ART_EINHEIT)
    {
        return true;
    }
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE)
    {
        return comptime_schablone_lesen(l, dt, versatz);
    }
    if (dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        // Rohe Bytes der Vereinigung übernehmen (Zeiger/Text wurden bereits in der Semantik ausgeschlossen)
        g64 rest = dt->größe;
        g64 pos = versatz;
        while (rest >= 8)
        {
            if (!comptime_skalar_lesen(l, SPF_IR_TYP_N64, pos))
            {
                return false;
            }
            pos += 8;
            rest -= 8;
        }
        while (rest > 0)
        {
            if (!comptime_skalar_lesen(l, SPF_IR_TYP_N8, pos))
            {
                return false;
            }
            pos += 1;
            rest -= 1;
        }
        return true;
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        SEM_datentyp_t* basis = dt->feld.basis;
        if (basis == NULL || dt->feld.anzahl < 0)
        {
            return false;
        }
        // Schrittweite wie beim Indexzugriff im Senker
        g64 schritt = basis->größe > 0 ? basis->größe : spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(basis));
        for (g64 i = 0; i < dt->feld.anzahl; ++i)
        {
            if (!comptime_wert_lesen(l, basis, versatz + i * schritt))
            {
                return false;
            }
        }
        return true;
    }
    if (dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.hat_payload)
    {
        return comptime_variante_lesen(l, dt, versatz);
    }
    if (dt->art == SPF_DATENTYP_ART_BÜNDEL && dt->größe == 32)
    {
        SPF_ir_typ_e hälfte = spf_ir_typ_hälfte(spf_ir_typ_von_datentyp(dt));
        return comptime_skalar_lesen(l, hälfte, versatz) && comptime_skalar_lesen(l, hälfte, versatz + 16);
    }
    if (dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return comptime_typ_lesen(l, versatz);
    }
    if (dt->art == SPF_DATENTYP_ART_TEXT || dt->art == SPF_DATENTYP_ART_CODE)
    {
        SYN_konstante_t k = { .versatz = versatz, .ir_typ = (g32)SPF_IR_TYP_TEXT };
        if (versatz < 0 || !comptime_text_kopieren(l->speicher, l->erg, (n64)versatz, (n64)l->größe, &k.text))
        {
            return false;
        }
        bis_sf_hinzufügen(l->speicher, &l->konstanten, k);
        return true;
    }
    return comptime_skalar_lesen(l, spf_ir_typ_von_datentyp(dt), versatz);
}

static void
comptime_fremd_melden(
    BIS_speicher_t* speicher,
    SPF_diagnostik_t* diag,
    SPF_spanne_t spanne,
    SPF_diagnostik_schwere_e schwere,
    const char* muster,
    BIS_text_t routine)
{
    char puffer[512];
    snprintf(puffer, sizeof(puffer), muster, (int)routine.größe, routine.daten);
    char* kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(puffer) + 1);
    strcpy(kopie, puffer);
    spf_diagnostik_melden_fehler(speicher, diag, spanne,
        spf_fehler_mit_schwere(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_FREMD_FEHLER, schwere));
}

// Ein »#!«, gesenkt und übersetzt, aber noch nicht ausgeführt
typedef struct SPF_comptime_lauf_t
{
    SPF_ir_modul_t* modul;
    SPF_ir_routine_t* routine;
    SPF_senker_t* senker;
    void* artefakt; // NULL: nicht übersetzbar, die Diagnose steht in `diag`
    SPF_ir_routine_t* mit_werkbank;
    SPF_ir_routine_t* nach_außen;
} SPF_comptime_lauf_t;

static SPF_comptime_lauf_t
comptime_vorbereiten(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik,
    SPF_diagnostik_t* diag,
    const SPF_backend_t* vm,
    SYN_knoten_t* k,
    n64 nummer,
    w32 in_sitzung)
{
    SPF_comptime_lauf_t erg = {0};
    // Aktuellen Stand senken (bereits gefaltete innere #! stehen als Konstanten bereit)
    SPF_senker_t* senker = spf_senker_erstellen(speicher);
    spf_senker_init(speicher, senker, schöpfer, asb, semantik);
    senker->nur_anfangswerte = true;
    senker->in_sitzung = in_sitzung;
    senker->diagnostik = diag;
    erg.senker = senker;

    char name[64];
    snprintf(name, sizeof(name), "__comptime_%llu", (unsigned long long)nummer);
    char* name_kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(name) + 1);
    strcpy(name_kopie, name);
    senker->ausführen = k;
    senker->ausführen_name = bis_text(name_kopie);
    erg.modul = spf_senker_ausführen(senker);
    if (erg.modul == NULL)
    {
        return erg;
    }
    erg.routine = bis_sf_element(&erg.modul->routinen, (n64)senker->ausführen_id);
    erg.artefakt = vm->Übersetzen(speicher, erg.modul, diag);
    if (erg.artefakt != NULL)
    {
        erg.mit_werkbank = spf_ir_werkbank_erreichbar(speicher, erg.modul, erg.routine->id, false);
        erg.nach_außen = spf_ir_fremd_erreichbar(speicher, erg.modul, erg.routine->id);
    }
    return erg;
}

static void
comptime_routine_teile_sammeln(BIS_speicher_t* speicher, SYN_ausdruck_t* e, SPF_comptime_liste_t* liste)
{
    comptime_feld_sammeln(speicher, e->routine.parameter, liste);
    comptime_feld_sammeln(speicher, e->routine.eingeprägt, liste);
    for (g32 i = 0; i < bis_feld_anzahl(e->routine.rückgaben); ++i)
    {
        const SYN_rückgabe_eintrag_t* r = bis_feld_zgr_element(e->routine.rückgaben, i);
        comptime_knoten_sammeln(speicher, r->standard, liste);
    }
    comptime_knoten_sammeln(speicher, e->routine.einfang, liste);
    comptime_knoten_sammeln(speicher, e->routine.rumpf, liste);
}

// Leer außerhalb von Ausprägungen
static BIS_text_t
comptime_routine_von(SPF_comptime_herkünfte_t* herkünfte, const SYN_knoten_t* k)
{
    for (n64 i = 0; i < bis_sf_anzahl(herkünfte); ++i)
    {
        const SPF_comptime_herkunft_t* h = bis_sf_element(herkünfte, i);
        if (h->knoten == k)
        {
            return h->routine;
        }
    }
    return bis_text("");
}

// Leer, wenn das Ergebnis nicht wiederzuerkennen ist: ohne Quelltext, oder wenn dieselbe Stelle mehrmals vorkommt
// (und nicht am Namen der Ausprägung zu unterscheiden). Ändert sich eine Datei, gelten ihre Ergebnisse nicht mehr
static BIS_text_t
comptime_schlüssel(
    BIS_speicher_t* speicher, const SPF_schöpfer_t* schöpfer, SPF_comptime_liste_t* liste,
    SPF_comptime_herkünfte_t* herkünfte, const SYN_knoten_t* k)
{
    BIS_text_t routine = comptime_routine_von(herkünfte, k);
    const SPF_spanne_t* s = &k->spanne;
    BIS_text_t text = spf_stelle_text(&s->von);
    if (text.daten == NULL || s->bis.versatz <= s->von.versatz || s->bis.versatz > text.größe)
    {
        return bis_text("");
    }
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        const SYN_knoten_t* anderer = bis_sf_wert(liste, i);
        if (anderer != NULL && anderer != k && anderer->spanne.von.versatz == s->von.versatz &&
            spf_stelle_text(&anderer->spanne.von).daten == spf_stelle_text(&s->von).daten &&
            bis_text_ist_gleich(comptime_routine_von(herkünfte, anderer), routine))
        {
            return bis_text("");
        }
    }
    w32 wächst = schöpfer->fortsetzung != NULL && bis_text_ist_gleich(spf_stelle_datei(&s->von), schöpfer->fortsetzung->quelle);
    n64 prägung = wächst ? 0 : spf_fortsetzung_prägung(spf_stelle_text(&s->von));
    g64 platz = spf_stelle_datei(&s->von).größe + routine.größe + (s->bis.versatz - s->von.versatz) + 64;
    char* erg = (char*)speicher->Anfordern(speicher, platz);
    snprintf(erg, (size_t)platz, "%.*s@%d#%llx%.*s:%.*s", (int)spf_stelle_datei(&s->von).größe,
        spf_stelle_datei(&s->von).daten, (int)s->von.versatz, (unsigned long long)prägung, (int)routine.größe, routine.daten,
        (int)(s->bis.versatz - s->von.versatz), spf_stelle_text(&s->von).daten + s->von.versatz);
    return bis_text(erg);
}

static BIS_text_t
comptime_text_behalten(BIS_speicher_t* speicher, BIS_text_t text)
{
    char* kopie = (char*)speicher->Anfordern(speicher, text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(kopie, text.daten, (size_t)text.größe);
    }
    kopie[text.größe] = '\0';
    text.daten = kopie;
    return text;
}

static void
comptime_merken(SPF_comptime_gedächtnis_t* g, BIS_text_t schlüssel, const SYN_knoten_t* k)
{
    SPF_comptime_ergebnis_t neu = {
        .schlüssel = comptime_text_behalten(g->speicher, schlüssel),
        .konstanten_anzahl = k->konstanten_anzahl,
        .ist_konstante_bekannt = k->ist_konstante_bekannt,
    };
    if (k->wert != NULL)
    {
        if (k->wert->art == BIS_WERT_ART_TEXT)
        {
            neu.wert = bis_wert_text(g->speicher, comptime_text_behalten(g->speicher, k->wert->wert_txt));
        }
        else
        {
            neu.wert = (BIS_wert_t*)g->speicher->Anfordern(g->speicher, (g64)sizeof(BIS_wert_t));
            *neu.wert = *k->wert;
        }
    }
    if (k->konstanten != NULL)
    {
        neu.konstanten = (SYN_konstante_t*)g->speicher->Anfordern(
            g->speicher, ((g64)k->konstanten_anzahl + 1) * (g64)sizeof(SYN_konstante_t));
        for (g32 i = 0; i < k->konstanten_anzahl; ++i)
        {
            neu.konstanten[i] = k->konstanten[i];
            neu.konstanten[i].text = comptime_text_behalten(g->speicher, k->konstanten[i].text);
        }
    }
    bis_sf_hinzufügen(g->speicher, &g->ergebnisse, neu);
}

static w32
comptime_erinnern(SPF_comptime_gedächtnis_t* g, BIS_text_t schlüssel, SYN_knoten_t* k)
{
    for (n64 i = 0; i < bis_sf_anzahl(&g->ergebnisse); ++i)
    {
        const SPF_comptime_ergebnis_t* e = bis_sf_element(&g->ergebnisse, i);
        if (bis_text_ist_gleich(e->schlüssel, schlüssel))
        {
            k->wert = e->wert;
            k->konstanten = e->konstanten;
            k->konstanten_anzahl = e->konstanten_anzahl;
            k->ist_konstante_bekannt = e->ist_konstante_bekannt;
            return true;
        }
    }
    return false;
}

static w32
comptime_liste_enthält(SPF_comptime_liste_t* liste, const SYN_knoten_t* k)
{
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        if (bis_sf_wert(liste, i) == k)
        {
            return true;
        }
    }
    return false;
}

static void
comptime_herkunft_merken(
    BIS_speicher_t* speicher, SPF_comptime_liste_t* liste, n64 ab, BIS_text_t name, SPF_comptime_herkünfte_t* herkünfte)
{
    for (n64 i = ab; i < bis_sf_anzahl(liste); ++i)
    {
        SPF_comptime_herkunft_t h = { .knoten = bis_sf_wert(liste, i), .routine = name };
        bis_sf_hinzufügen(speicher, herkünfte, h);
    }
}

// Die Standardwerte der Felder generischer Typen: Jede Ausprägung hat eigene Knoten
static void
comptime_typen_sammeln(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_comptime_liste_t* liste, SPF_comptime_herkünfte_t* herkünfte)
{
    for (n64 i = 0; semantik != NULL && i < bis_sf_anzahl(&semantik->monomorph_typen); ++i)
    {
        const SEM_monomorph_typ_t* mt = bis_sf_element(&semantik->monomorph_typen, i);
        const SEM_datentyp_t* dt = mt->datentyp;
        if (dt == NULL || dt->art != SPF_DATENTYP_ART_SCHABLONE || sem_enthält_generik_param(dt, 0))
        {
            continue;
        }
        n64 vorher = bis_sf_anzahl(liste);
        for (g32 f = 0; f < bis_feld_anzahl(dt->schablone.eigenschaften); ++f)
        {
            const SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, f);
            comptime_knoten_sammeln(speicher, e->standard, liste);
        }
        comptime_herkunft_merken(speicher, liste, vorher, mt->schlüssel, herkünfte);
    }
}

static void
comptime_routine_sammeln(
    BIS_speicher_t* speicher, SYN_knoten_t* deklaration, BIS_text_t name, SPF_comptime_liste_t* liste,
    SPF_comptime_herkünfte_t* herkünfte)
{
    n64 vorher = bis_sf_anzahl(liste);
    SYN_knoten_t* routine = deklaration != NULL && deklaration->deklaration != NULL
        ? deklaration->deklaration->routine.ausdruck : NULL;
    if (routine != NULL && routine->art == AST_KNOTEN_AUSDRUCK_ROUTINE && routine->ausdruck != NULL)
    {
        // Nicht über den Knoten selbst: an einer Ausprägung hängen noch die Typparameter der Vorlage
        comptime_routine_teile_sammeln(speicher, routine->ausdruck, liste);
    }
    comptime_herkunft_merken(speicher, liste, vorher, name, herkünfte);
}

// Ein »#!« läuft nur beim Erstellen, auch in Modulen und in jeder Ausprägung: erst die Module, dann das Hauptprogramm in
// der Reihenfolge im Quelltext, dann die Ausprägungen
static void
comptime_module_sammeln(BIS_speicher_t* speicher, const SPF_schöpfer_t* schöpfer, SPF_comptime_liste_t* liste)
{
    SPF_modul_speicher_t* ms = schöpfer != NULL ? schöpfer->module : NULL;
    // Jedes Modul hinter denen, die es importiert
    for (n64 rang = 0; ms != NULL && rang < ms->geladen_anzahl; ++rang)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&ms->module); ++i)
        {
            const SPF_modul_t* m = bis_sf_element(&ms->module, i);
            if (m->status == SPF_MODUL_STATUS_GELADEN && m->asb != NULL && m->rang == rang)
            {
                comptime_feld_sammeln(speicher, m->asb->anweisungen, liste);
            }
        }
    }
}

static void
comptime_ausprägungen_sammeln(
    BIS_speicher_t* speicher, const SPF_schöpfer_t* schöpfer, SEM_t* semantik, SPF_comptime_liste_t* liste,
    SPF_comptime_herkünfte_t* herkünfte)
{
    if (semantik == NULL)
    {
        return;
    }

    // Anders als die Routinen stehen die Typen, die ein Modul ausprägt, nur in dessen Liste
    SPF_modul_speicher_t* ms = schöpfer != NULL ? schöpfer->module : NULL;
    for (n64 i = 0; ms != NULL && i < bis_sf_anzahl(&ms->module); ++i)
    {
        const SPF_modul_t* m = bis_sf_element(&ms->module, i);
        if (m->status == SPF_MODUL_STATUS_GELADEN)
        {
            comptime_typen_sammeln(speicher, m->semantik, liste, herkünfte);
        }
    }

    comptime_typen_sammeln(speicher, semantik, liste, herkünfte);
    // Dieselben Routinen wie in senker_impls_und_generiks_senken
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || senker_impl_ist_offen(imp) || imp->nur_signatur)
        {
            continue;
        }
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            const SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
            if (!me->symbol->datentyp->ist_generisch_vorlage)
            {
                comptime_routine_sammeln(speicher, me->deklaration, me->ir_name, liste, herkünfte);
            }
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->monomorph_routinen); ++i)
    {
        const SEM_monomorph_routine_t* mr = bis_sf_element(&semantik->monomorph_routinen, i);
        if (!mr->verworfen)
        {
            comptime_routine_sammeln(speicher, mr->deklaration, mr->schlüssel, liste, herkünfte);
        }
    }
}

w32
spf_comptime_ausführen(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik,
    SPF_comptime_optionen_t optionen)
{
    if (speicher == NULL || asb == NULL)
    {
        return false;
    }

    SPF_diagnostik_t* diag = semantik != NULL ? semantik->diagnostik : spf_diagnostik(speicher);

    if (spf_schöpfer_comptime_begonnen(schöpfer, asb->dateiname, asb, semantik, diag) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return false;
    }

    SPF_comptime_liste_t arbeitsliste = {0};
    SPF_comptime_herkünfte_t herkünfte = {0};
    bis_sf_init(&arbeitsliste);
    bis_sf_init(&herkünfte);
    if (optionen.nur != NULL)
    {
        comptime_knoten_sammeln(speicher, optionen.nur, &arbeitsliste);
    }
    else
    {
        if (!optionen.ohne_module)
        {
            comptime_module_sammeln(speicher, schöpfer, &arbeitsliste);
        }
        comptime_feld_sammeln(speicher, asb->anweisungen, &arbeitsliste);
        if (!optionen.ohne_module)
        {
            comptime_ausprägungen_sammeln(speicher, schöpfer, semantik, &arbeitsliste, &herkünfte);
        }
    }

    n64 anzahl = bis_sf_anzahl(&arbeitsliste);
    if (anzahl == 0)
    {
        spf_schöpfer_comptime_beendet(schöpfer, asb->dateiname, asb, semantik, true, diag);
        return true;
    }

    SPF_backend_t vm = spf_vm_backend();
    SPF_backend_optionen_t vm_opt = {
        .max_schritte = optionen.max_schritte > 0 ? optionen.max_schritte : SPF_COMPTIME_STANDARD_FUEL,
        // Weniger als im Programm: Der Wegwerf-Speicher wird für jedes »#!« neu genullt
        .speicher_größe = 1024 * 1024,
        .ausgabe = optionen.ausgabe,
    };

    w32 alles_ok = true;

    // Jede Auswertung senkt das Programm neu und braucht den Speicher einer ganzen VM; behalten wird nur das Ergebnis.
    // Der Wegwerf-Speicher wird darum nach jeder zurückgesetzt. Empfänger von Ereignissen und eine Werkbank dürfen
    // Zeiger auf das Modul behalten: dann bleibt alles im dauerhaften Speicher.
    w32 darf_wegwerfen = optionen.werkbank == NULL && (schöpfer == NULL || schöpfer->empfänger.stamm == NULL);
    BIS_speicher_t wegwerf = bis_speicher_scratch_erstellen(0);

    // Braucht ein »#!« ein anderes, das noch kein Ergebnis hat, kommt das zuerst dran: sonst liefe es doppelt
    SPF_comptime_liste_t stapel = {0};
    SPF_comptime_liste_t begonnen = {0};
    SPF_comptime_liste_t bearbeitet = {0};
    bis_sf_init(&stapel);
    bis_sf_init(&begonnen);
    bis_sf_init(&bearbeitet);
    for (n64 i = anzahl; i > 0; --i)
    {
        bis_sf_hinzufügen(speicher, &stapel, bis_sf_wert(&arbeitsliste, i - 1));
    }

    while (bis_sf_anzahl(&stapel) > 0)
    {
        SYN_knoten_t* k = bis_sf_wert(&stapel, bis_sf_anzahl(&stapel) - 1);
        // `ergo #! …` wird zweimal gesammelt; ein unausgewertetes »#!« darf nur einmal gemeldet werden
        if (k == NULL || k->ausdruck == NULL || k->ausdruck->ausführen.ausdruck == NULL ||
            k->wert != NULL || k->ist_konstante_bekannt || comptime_liste_enthält(&bearbeitet, k))
        {
            bis_sf_entfernen_ende(&stapel);
            continue;
        }

        BIS_text_t schlüssel = optionen.gedächtnis != NULL && comptime_liste_enthält(&arbeitsliste, k)
            ? comptime_schlüssel(speicher, schöpfer, &arbeitsliste, &herkünfte, k) : bis_text("");
        if (schlüssel.größe > 0 && comptime_erinnern(optionen.gedächtnis, schlüssel, k))
        {
            bis_sf_entfernen_ende(&stapel); // auch ohne Wert: sonst käme es immer wieder dran
            continue;
        }

        BIS_speicher_t* ablage = darf_wegwerfen ? &wegwerf : speicher;
        wegwerf.Zurücksetzen(&wegwerf);
        SPF_diagnostik_t* meldungen = darf_wegwerfen ? spf_diagnostik(&wegwerf) : diag;
        w32 in_sitzung = optionen.gedächtnis != NULL;
        n64 nummer = bis_sf_anzahl(&bearbeitet);
        SPF_comptime_lauf_t lauf =
            comptime_vorbereiten(ablage, schöpfer, asb, semantik, meldungen, &vm, k, nummer, in_sitzung);

        if (!comptime_liste_enthält(&begonnen, k))
        {
            bis_sf_hinzufügen(speicher, &begonnen, k);
        }
        w32 warten = false;
        for (n64 i = bis_sf_anzahl(&lauf.senker->offene); i > 0; --i)
        {
            const SPF_senker_offen_t* offen = bis_sf_element(&lauf.senker->offene, i - 1);
            if (offen->gebraucht && !comptime_liste_enthält(&begonnen, offen->knoten))
            {
                bis_sf_hinzufügen(speicher, &stapel, offen->knoten);
                warten = true;
            }
        }
        if (warten)
        {
            continue;
        }
        bis_sf_hinzufügen(speicher, &bearbeitet, k);
        if (darf_wegwerfen &&
            (lauf.artefakt == NULL || lauf.nach_außen != NULL || lauf.mit_werkbank != NULL ||
             bis_feld_anzahl(meldungen->meldungen) > 0))
        {
            // Diagnosen müssen bleiben, und fremder Code darf Zeiger in den Speicher der VM behalten: noch einmal, dauerhaft
            ablage = speicher;
            lauf = comptime_vorbereiten(ablage, schöpfer, asb, semantik, diag, &vm, k, nummer, in_sitzung);
        }
        if (lauf.artefakt == NULL)
        {
            alles_ok = false;
            continue;
        }

        BIS_text_t kreis = lauf.senker->ausführen_kreis;
        if (kreis.größe > 0)
        {
            spf_diagnostik_melden_fehler_kreis(speicher, diag, k->spanne, spf_diagnostik_formatieren(speicher,
                "Der Anfangswert von »%.*s« hängt von sich selbst ab: Dieses »#!« liest die Variable, "
                "bevor sie einen Wert hat.",
                (int)kreis.größe, kreis.daten));
            alles_ok = false;
            continue;
        }

        // Vor der Ausführung entscheiden: ein »#!« läuft ganz oder gar nicht
        vm_opt.fremd = NULL;
        vm_opt.fäden_verboten = true;
        vm_opt.werkbank = optionen.werkbank;
        vm_opt.code_schöpfer = schöpfer;
        vm_opt.code_stelle = k->spanne.von;
        SPF_ir_routine_t* mit_werkbank = lauf.mit_werkbank;
        if (mit_werkbank != NULL && optionen.werkbank == NULL)
        {
            comptime_fremd_melden(speicher, diag, k->spanne, SPF_DIAGNOSTIK_SCHWERE_HINWEIS,
                "»#!« nicht ausgewertet: »%.*s« benutzt eine Werkbank, und die gibt es hier nicht "
                "(»--check«, Language-Server, REPL).",
                mit_werkbank->name);
            if (optionen.übersprungen != NULL)
            {
                *optionen.übersprungen += 1;
            }
            continue;
        }
        SPF_ir_routine_t* nach_außen = lauf.nach_außen;
        if (nach_außen != NULL)
        {
            if (optionen.fremd == NULL)
            {
                comptime_fremd_melden(speicher, diag, k->spanne, SPF_DIAGNOSTIK_SCHWERE_HINWEIS,
                    "»#!« nicht ausgewertet: erreicht die fremde Routine »%.*s«, und fremder Code ist hier nicht erlaubt.",
                    nach_außen->fremd_symbol);
                if (optionen.übersprungen != NULL)
                {
                    *optionen.übersprungen += 1;
                }
                continue;
            }
            if (schöpfer != NULL && !spf_schöpfer_ziel_ist_host(schöpfer))
            {
                char muster[160];
                snprintf(muster, sizeof(muster),
                    "»#!« erreicht die fremde Routine »%%.*s«, aber das Ziel (%s) weicht vom Host (%s) ab.",
                    spf_schöpfer_ziel_name(schöpfer), spf_schöpfer_host_name());
                comptime_fremd_melden(speicher, diag, k->spanne, SPF_DIAGNOSTIK_SCHWERE_FEHLER,
                    muster, nach_außen->fremd_symbol);
                alles_ok = false;
                continue;
            }
            vm_opt.fremd = optionen.fremd;
        }

        w32 zusammengesetzt = comptime_ist_zusammengesetzt(k->datentyp);
        w32 ist_text = k->datentyp != NULL &&
            (k->datentyp->art == SPF_DATENTYP_ART_TEXT || k->datentyp->art == SPF_DATENTYP_ART_CODE);
        vm_opt.ergebnis_bytes = (zusammengesetzt || ist_text) && k->datentyp->größe > 0 ? (n64)k->datentyp->größe : 0;

        // Der Puffer wächst im Speicher des Laufs, und der ist danach weg
        SPF_ausgabe_puffer_t ausgabe = {0};
        bis_sf_init(&ausgabe);
        vm_opt.ausgabe_puffer = optionen.ausgabe_puffer != NULL ? &ausgabe : NULL;
        SPF_backend_ergebnis_t erg;
        if (optionen.gedächtnis != NULL)
        {
            vm_opt.fremd = optionen.fremd; // schon frühere Zeilen können C-Speicher in Variablen gelegt haben
            erg = spf_vm_sitzung_ausführen(ablage, optionen.gedächtnis->sitzung, lauf.artefakt, lauf.routine->id, vm_opt);
            spf_vm_sitzung_globale_vergessen(optionen.gedächtnis->sitzung);
        }
        else
        {
            erg = vm.Ausführen(ablage, lauf.artefakt, lauf.routine->name, vm_opt);
        }
        for (n64 i = 0; i < bis_sf_anzahl(&ausgabe); ++i)
        {
            bis_sf_hinzufügen(speicher, optionen.ausgabe_puffer, bis_sf_wert(&ausgabe, i));
        }
        if (!erg.erfolgreich)
        {
            char meldung[512];
            snprintf(meldung, sizeof(meldung), SPF_COMPTIME_FEHLGESCHLAGEN "%.*s",
                (int)erg.fehler_text.größe, erg.fehler_text.daten != NULL ? erg.fehler_text.daten : "Unbekannter Fehler");
            char* m_kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(meldung) + 1);
            strcpy(m_kopie, meldung);
            SPF_fehler_t* f = spf_fehler(speicher, bis_text(m_kopie), SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST);
            spf_diagnostik_melden_fehler(speicher, diag, k->spanne, f);
            alles_ok = false;
            continue;
        }

        if (zusammengesetzt)
        {
            SPF_comptime_leser_t leser = { .speicher = speicher, .erg = &erg, .größe = vm_opt.ergebnis_bytes,
                .senker = lauf.senker, .artefakt = lauf.artefakt };
            bis_sf_init(&leser.konstanten);
            if (vm_opt.ergebnis_bytes > 0 && !comptime_wert_lesen(&leser, k->datentyp, 0))
            {
                SPF_fehler_t* f = spf_fehler(speicher,
                    bis_text("Erstellungszeit-Ausführung (#!): Ergebnis kann nicht übernommen werden."),
                    SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST);
                spf_diagnostik_melden_fehler(speicher, diag, k->spanne, f);
                alles_ok = false;
                continue;
            }
            g32 k_anz = (g32)bis_sf_anzahl(&leser.konstanten);
            k->konstanten = (SYN_konstante_t*)speicher->Anfordern(
                speicher, (g64)(k_anz + 1) * (g64)sizeof(SYN_konstante_t));
            for (g32 j = 0; j < k_anz; ++j)
            {
                k->konstanten[j] = bis_sf_wert(&leser.konstanten, j);
            }
            k->konstanten_anzahl = k_anz;
            k->ist_konstante_bekannt = true;
            if (schlüssel.größe > 0)
            {
                comptime_merken(optionen.gedächtnis, schlüssel, k);
            }
            continue;
        }

        if (spf_ir_typ_ist_bündel(erg.rückgabe_typ))
        {
            k->konstanten = (SYN_konstante_t*)speicher->Anfordern(speicher, (g64)sizeof(SYN_konstante_t));
            k->konstanten[0] = (SYN_konstante_t){
                .ir_typ = (g32)erg.rückgabe_typ, .ganz = erg.rückgabe_ganz, .hoch = erg.rückgabe_hoch };
            k->konstanten_anzahl = 1;
            k->ist_konstante_bekannt = true;
            if (schlüssel.größe > 0)
            {
                comptime_merken(optionen.gedächtnis, schlüssel, k);
            }
            continue;
        }

        // Ergebnis als konstanten BIS_wert_t im AST ablegen
        if (ist_text)
        {
            BIS_text_t text = bis_text("");
            if (!comptime_text_kopieren(speicher, &erg, 0, vm_opt.ergebnis_bytes, &text))
            {
                SPF_fehler_t* f = spf_fehler(speicher,
                    bis_text("Erstellungszeit-Ausführung (#!): Ergebnis kann nicht übernommen werden."),
                    SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST);
                spf_diagnostik_melden_fehler(speicher, diag, k->spanne, f);
                alles_ok = false;
                continue;
            }
            k->wert = bis_wert_text(speicher, text);
        }
        else if (erg.rückgabe_typ == SPF_IR_TYP_BOOL)
        {
            k->wert = bis_wert_w32(speicher, erg.rückgabe_ganz != 0);
        }
        else if (spf_ir_typ_ist_dezimal(erg.rückgabe_typ))
        {
            k->wert = bis_wert_d64(speicher, erg.rückgabe_dezimal);
        }
        else if (erg.rückgabe_typ != SPF_IR_TYP_EINHEIT)
        {
            k->wert = bis_wert_g64(speicher, erg.rückgabe_ganz);
            if (spf_ir_typ_ist_128(erg.rückgabe_typ))
            {
                k->wert->wert_128.oben = erg.rückgabe_hoch;
            }
        }
        else if (comptime_ohne_ergebnis(k))
        {
            k->ist_konstante_bekannt = true; // gelaufen: im Programm bleibt nichts davon
        }
        if (schlüssel.größe > 0)
        {
            comptime_merken(optionen.gedächtnis, schlüssel, k);
        }
    }

    bis_speicher_scratch_zerstören(&wegwerf);
    spf_schöpfer_comptime_beendet(schöpfer, asb->dateiname, asb, semantik, alles_ok, diag);
    return alles_ok;
}
