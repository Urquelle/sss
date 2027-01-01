#include "spf/semantik.h"

#include "bis/feld.h"
#include "bis/paar.h"
#include "bis/stapel.h"
#include "bis/text.h"
#include "rt/sss_128.h"
#include "spf/asb.h"
#include "spf/asb_kinder.h"
#include "spf/datentyp.h"
#include "spf/diagnostik.h"
#include "spf/erweiterung.h"
#include "spf/lexer.h"
#include "spf/quelle.h"
#include "spf/schöpfer.h"
#include "spf/schlüsselwörter.h"
#include "spf/datentypen.h"
#include "spf/symbol.h"
#include "spf/syntax.h"
#include "spf/zone.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define SSS_HAUPTMETHODE "Ausführen"

static void sem_verweise_impl_kopf(SEM_t* semantik, SYN_deklaration_t* deklaration);
static void sem_verweise_generik_typ(SEM_t* semantik, SYN_knoten_t* knoten);
static void sem_verweis_rückgabe(SEM_t* semantik, const SEM_datentyp_t* routine_typ, g32 index, SPF_spanne_t anker);
static w32 sem_ist_erstellungszeit_wert(SEM_t* semantik, SYN_knoten_t* knoten);
static SYN_knoten_t* sem_ohne_klammern(const SYN_knoten_t* k);
static void sem_globale_bindung_registrieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten);
static void sem_globale_bindung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten);

// Ein Wert fehlt, und null ist für den Typ kein gültiger Wert (*T, *dyn, Routinenwert, …)
static void
sem_fehler_wert_fehlt(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* was, BIS_text_t name)
{
    char text[320];
    snprintf(text, sizeof(text),
        "%s%s%.*s%s fehlt: Null ist dafür kein gültiger Wert (Zeiger, »*dyn« und Routinenwerte sind nie leer). "
        "Gib einen Wert oder einen Feldstandard an.",
        was, name.größe > 0 ? " »" : "", (int)name.größe, name.größe > 0 ? name.daten : "", name.größe > 0 ? "«" : "");
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text(kopie));
}
static w32 sem_rückgabe_hat_standard(const SEM_datentyp_t* routine_typ, g32 index);
static w32 sem_rückgabe_hat_standards(const SEM_datentyp_t* routine_typ);
static w32 sem_rückgabe_alle_standards(const SEM_datentyp_t* routine_typ);
static void sem_ergo_auslassen_melden(BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_t* routine_typ,
    BIS_feld_t einträge, g32 modus, g32 werte, SPF_spanne_t spanne);
static g32 sem_aufruf_werte(SYN_knoten_t* knoten, SEM_datentyp_t** aufruf_dt);
static void sem_ergo_weiterreichen(BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_t* routine_typ,
    BIS_feld_t einträge, const SEM_datentyp_t* aufruf_dt, g32 werte, SPF_spanne_t spanne);
static w32 sem_konstante_ganzzahl_auswerten(SYN_knoten_t* knoten, g64* erg);
static void sem_routine_signatur_vorbereiten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, Syn_Deklaration* knoten);
static w32 sem_überladung_möglich(const SEM_symbol_t* vorhanden, SYN_knoten_t* dekl);
static SEM_symbol_t* sem_überladung_anhängen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* kopf, const SEM_symbol_t* neu);
static void sem_überladungen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik);
static w32 sem_überladung_auflösen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten);
static w32 sem_überladung_importieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* vorhanden, const SEM_symbol_t* symbol);
static void sem_impl_überladungen_eintragen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* imp);
static SEM_impl_methode_t* sem_methode_mit_ego(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* imp, SEM_impl_methode_t* gefunden);
static SEM_impl_methode_t* sem_methode_überladung_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten,
    SEM_impl_eintrag_t* imp, SEM_impl_methode_t* gefunden, g32 versatz);
typedef struct SEM_operator_verträge_t
{
    const char* vertrag;     // gleicher Typ auf beiden Seiten, NULL: der Operator ist nicht überladbar
    const char* methode;
    const char* vertrag_mit; // Vertrag mit der Art des rechten Operanden (`…Mit[R]`), sss-59j
    const char* methode_mit;
    w32 negieren;
    g32 vergleich_op;
} SEM_operator_verträge_t;
static SEM_operator_verträge_t sem_operator_verträge(g32 op);
static w32 sem_ist_kompositum(const SYN_knoten_t* k);
static SEM_datentyp_t* sem_operator_kompositum_typ(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* links, g32 op);
static g32 sem_operator_gemischt_versuchen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten,
    const char* mv_name, const char* mm_name, w32 negieren, g32 vgl_op);
static w32 sem_zusammengesetzte_zuweisung_umschreiben(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten);
static void sem_überladung_als_wert_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ziel, SEM_datentyp_t* erwartet);
static w32 sem_ist_format_signatur(BIS_feld_t parameter);
static w32 sem_ist_feste_zahl(SEM_datentyp_t* dt);
static void sem_untypisiert_umtypen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* ziel, w32 streng);
static void sem_operanden_umtypen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet);
static void sem_format_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* bündel);
static void sem_annahmen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik);
static w32 sem_selbst_ist_modul_datei(SPF_spanne_t ort, const SYN_knoten_t* dekl);
static void sem_selbst_abschluss(BIS_speicher_t* speicher, SEM_t* semantik);
// In spf/bedingt.c: Teilausdruck mit Aufrufen eines abhängigen `#wenn` ausführen; liefert den Knoten
// mit Wert und Typ, NULL bei Fehler oder noch offenen Parametern
static SYN_knoten_t* spf_bedingt_abhängig_ausführen(SEM_t* semantik, SYN_knoten_t* ausdruck);
static w32 spf_bedingt_abhängig_einfügen(SEM_t* semantik, SYN_knoten_t* knoten, BIS_text_t text, BIS_feld_t* zweig);
// In spf/anpassen.c: führt den Block von `#anpassen` der generischen Routine `vorlage` aus und setzt Typen und Werte neu
typedef enum SEM_anpassung_e
{
    SEM_ANPASSUNG_GILT,      // auch ohne `#anpassen`
    SEM_ANPASSUNG_ABGELEHNT, // der Grund steht in semantik->anpassung_grund
    SEM_ANPASSUNG_FEHLER,    // im Block selbst, gemeldet
} SEM_anpassung_e;
static SEM_anpassung_e sem_anpassen(
    SEM_t* semantik, SEM_symbol_t* vorlage, SEM_datentyp_t** typen, g64* konst, w32* ist_konst, g32 anzahl);
static void anpassen_verweise_melden(SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* block);
static w32 sem_schranke_im_hauptprogramm(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
static void sem_marken_übernehmen(SEM_datentyp_t* schablone, SYN_knoten_t* eigenschaft);
static w32 sem_selbst_aufruf_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_symbol_t* basis);
static void sem_selbst_beliebig_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet);

// Ab SEM_MAX_TIEFE wird nicht weiter geprüft: das muss gemeldet werden, sonst entsteht falscher Code
static void
sem_melden_zu_tief(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne)
{
    if (semantik->zu_tief_gemeldet)
    {
        return;
    }
    semantik->zu_tief_gemeldet = true;
    char text[200];
    snprintf(text, sizeof(text),
        "Maximale Verschachtelungstiefe überschritten (höchstens %d Ebenen; lange Ausdrücke in "
        "Zwischenschritte aufteilen).",
        SEM_MAX_TIEFE);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, spanne,
        spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK));
}

static w32
sem_ist_logisch(g32 op)
{
    return op == AST_AUSDRUCK_BINÄR_LUND || op == AST_AUSDRUCK_BINÄR_LODER;
}

// Der linke Operand, wenn er die Operatorkette fortsetzt, sonst NULL
static SYN_knoten_t*
sem_kette_links(const SYN_knoten_t* knoten)
{
    SYN_knoten_t* links = knoten->ausdruck->binär.links;
    return links != NULL && links->art == AST_KNOTEN_AUSDRUCK_BINÄR && links->ausdruck != NULL &&
        links->herkunft_zone == NULL ? links : NULL;
}

// Was der laufende Ausdruck jetzt noch meldet, ist ein Fehler dieser Art (SSS_fehler_e)
static void
sem_kann_fehlen(SEM_t* semantik, n32 fehler)
{
    semantik->fehlt = fehler;
    semantik->fehlt_ab = bis_feld_anzahl(semantik->diagnostik->meldungen);
}

// Der Wert passt nicht zu `ziel`: Hat eine Erweiterung daraus einen anderen gemacht? Der ist dann schon geprüft
static w32
sem_wert_umwandeln(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* ziel, SYN_knoten_t* wert)
{
    SYN_knoten_t* innen = wert;
    while (innen->art == AST_KNOTEN_AUSDRUCK_KLAMMER && innen->ausdruck->klammer.ausdruck != NULL)
    {
        innen = innen->ausdruck->klammer.ausdruck;
    }
    if (!spf_erweiterung_umwandeln(semantik, innen, ziel))
    {
        return false;
    }
    sem_ausdruck_analysieren(speicher, semantik, wert, ziel);
    return true;
}

// Unwahr, wenn der geprüfte `wert` keinen Typ hat, der in `ziel` passt. Hatte erst sein Ersatz einen Fehler, ist der gemeldet
static w32
sem_wert_passt(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* ziel, SYN_knoten_t* wert)
{
    w32 ersetzt = false;
    while (!(ersetzt && !Datentyp_Gültig(wert->datentyp)) &&
        !sem_typ_kompatibel_mit_dyn(semantik, ziel, wert->datentyp, false))
    {
        if (!sem_wert_umwandeln(speicher, semantik, ziel, wert))
        {
            return false;
        }
        ersetzt = true;
    }
    return true;
}

// Dasselbe für Bedingungen
static w32
sem_wert_ist_bool(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* wert)
{
    while (Datentyp_Gültig(wert->datentyp) && wert->datentyp->art != SPF_DATENTYP_ART_BOOL)
    {
        if (!sem_wert_umwandeln(speicher, semantik, semantik->typen.bool_typ, wert))
        {
            return false;
        }
    }
    return true;
}

static SEM_symbol_t* sem_zeigerziel_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t name);
static void sem_instanz_fertigstellen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp);
static w32 sem_alias_ist_offen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SPF_spanne_t spanne);
static void sem_alias_auflösen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* ziel);
static void sem_layout_aufschieben(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp);
// In spf/semantik_lambda.c
static w32 sem_ist_lambda_ohne_rückgabe(const SYN_knoten_t* k);
static w32 sem_lambda_fängt_ein(SEM_t* semantik, BIS_text_t name);
// In spf/semantik_prägung.c
static void sem_prägungen_aufbauen(BIS_speicher_t* speicher, SEM_t* semantik);
static void sem_prägung_deklaration_aufbauen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* dekl);
static void sem_eingeprägte_vorbereiten(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* routine);
static void sem_prägung_ausdruck_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten);
// In spf/semantik_closure.c
static SYN_ausdruck_t* sem_ist_lambda(const SYN_knoten_t* k);
static w32 sem_ist_closure(const SYN_knoten_t* k);
static void sem_closure_binden(const SYN_knoten_t* k);
static void sem_closure_global_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* init);
static w32 sem_closure_passt_zu(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* arg, SEM_datentyp_t* ziel);
static void sem_closure_namen_einführen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* methode, SEM_datentyp_t* typ);
static void sem_closure_signatur_ergänzen(SEM_symbol_t* methode, const SEM_datentyp_t* vertrag_signatur);
static void sem_closure_signatur_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_impl_eintrag_t* impl,
    const SEM_datentyp_t* erwartet, const SEM_datentyp_t* vorhanden);
// Welche Namen eines Typs `mit Farbe.` sichtbar macht (spf/semantik_mit.c)
typedef enum
{
    SEM_MIT_ALLES,
    SEM_MIT_NUR_FÄLLE,   // Dateiebene, vor den Signaturen
    SEM_MIT_NACH_FÄLLEN, // Dateiebene, nachdem alle `impl` erfasst sind
} SEM_mit_stufe_e;

// In spf/semantik_einbettung.c, spf/semantik_erbe.c und spf/semantik_mit.c
static w32 sem_einbettung_ist_verbund(const SEM_datentyp_t* datentyp);
static w32 sem_hat_einbettung(SEM_datentyp_t* datentyp);
static g32 sem_einbettung_feld_anzahl(SEM_datentyp_t* datentyp);
static SEM_datentyp_schablone_eigenschaft_t* sem_einbettung_feld(SEM_datentyp_t* datentyp, g32 index);
static SEM_impl_eintrag_t* sem_vertrag_erben(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
static w32 sem_vertrag_nach_name_erben(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_text_t name);
static w32 sem_erbe_absehbar(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
static w32 sem_erbe_hindernis_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne,
    SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
static void sem_erbe_methode_füllen(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_impl_eintrag_t* impl, SEM_zone_t* zone,
    SYN_knoten_t* klon, const SEM_datentyp_vertrag_methode_t* vm);
static void sem_erbe_muster_gruppieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_muster_knoten_t* muster, SEM_datentyp_t* schablone);
static SEM_datentyp_t* sem_assoziiert_besitzer(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_text_t name, g32 tiefe,
    w32* mehrere, SEM_datentyp_t** bei_ego);
static w32 sem_mit_fall_im_muster_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_muster_knoten_t* muster, const SEM_datentyp_t* datentyp);
#include "spf/semantik_lokal.c"
#include "spf/semantik_generik.c"
#include "spf/semantik_bedingt.c"
#include "spf/semantik_annahme.c"
#include "spf/semantik_standard.c"
#include "spf/semantik_zuweisung.c"

static SEM_datentyp_t*
sem_system_typ_suchen(SEM_zone_t* system, char* name)
{
    SEM_symbol_t* sym = spf_sem_zone_symbol_suchen(system, bis_text(name), false);
    return sym != NULL ? sym->datentyp : NULL;
}

static SEM_datentyp_t*
sem_typ_konkretisieren(SEM_t* semantik, SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return NULL;
    }

    if ((dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
    {
        if (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL)
        {
            if (dt->größe == 16)
            {
                return sem_datentyp_ist_vorzeichenlos(dt) ? semantik->typen.n128 : semantik->typen.g128;
            }
            if (dt->größe == 8)
            {
                return sem_datentyp_ist_vorzeichenlos(dt) ? semantik->typen.n64 : semantik->typen.g64;
            }
            return semantik->typen.g32;
        }
        if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
        {
            return semantik->typen.dez32;
        }
    }

    return dt;
}

static void
sem_basis_typen_laden(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* system)
{
    if (system != NULL && spf_sem_zone_symbol_suchen(system, bis_text("G32"), false) == NULL)
    {
        sem_system_zone_init(speicher, system);
    }

    semantik->typen.n8      = sem_system_typ_suchen(system, "N8");
    semantik->typen.n16     = sem_system_typ_suchen(system, "N16");
    semantik->typen.n32     = sem_system_typ_suchen(system, "N32");
    semantik->typen.n64     = sem_system_typ_suchen(system, "N64");
    semantik->typen.n128    = sem_system_typ_suchen(system, "N128");

    semantik->typen.g8      = sem_system_typ_suchen(system, "G8");
    semantik->typen.g16     = sem_system_typ_suchen(system, "G16");
    semantik->typen.g32     = sem_system_typ_suchen(system, "G32");
    semantik->typen.g64     = sem_system_typ_suchen(system, "G64");
    semantik->typen.g128    = sem_system_typ_suchen(system, "G128");

    semantik->typen.dez32   = sem_system_typ_suchen(system, "D32");
    semantik->typen.dez64   = sem_system_typ_suchen(system, "D64");

    semantik->typen.text     = sem_system_typ_suchen(system, "Text");
    semantik->typen.code     = sem_system_typ_suchen(system, "Code");
    semantik->typen.bool_typ = sem_system_typ_suchen(system, "Bool");
    semantik->typen.einheit  = sem_system_typ_suchen(system, "Einheit");

    semantik->typen.ungültig = sem_datentyp_ungültig(speicher, NULL);

    semantik->typen.literal_ganzzahl = sem_datentyp(
        speicher,
        SPF_DATENTYP_ART_GANZE_ZAHL,
        4,
        true,
        SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_UNTYPISIERT);
    if (semantik->typen.g32 != NULL)
    {
        semantik->typen.literal_ganzzahl->symbol = semantik->typen.g32->symbol;
    }

    // Literale, die nicht in G32 passen: bleiben untypisiert, werden ohne Vorgabe G64, N64, G128 bzw. N128
    SEM_datentyp_t** breite_ziele[4] = {
        &semantik->typen.literal_g64, &semantik->typen.literal_n64,
        &semantik->typen.literal_g128, &semantik->typen.literal_n128,
    };
    SEM_datentyp_t* vorbilder[4] = { semantik->typen.g64, semantik->typen.n64, semantik->typen.g128, semantik->typen.n128 };
    for (g32 i = 0; i < 4; ++i)
    {
        SEM_datentyp_t* breit = sem_datentyp(
            speicher, SPF_DATENTYP_ART_GANZE_ZAHL, i < 2 ? 8 : 16, true,
            SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_UNTYPISIERT |
                (i % 2 == 1 ? SPF_DATENTYP_MERKMAL_VORZEICHENLOS : 0));
        if (vorbilder[i] != NULL)
        {
            breit->symbol = vorbilder[i]->symbol;
        }
        *breite_ziele[i] = breit;
    }

    semantik->typen.literal_dezimalzahl = sem_datentyp(
        speicher,
        SPF_DATENTYP_ART_DEZIMAL_ZAHL,
        4,
        true,
        SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_UNTYPISIERT);
    if (semantik->typen.dez32 != NULL)
    {
        semantik->typen.literal_dezimalzahl->symbol = semantik->typen.dez32->symbol;
    }

    semantik->typen.symbol_wahr   = spf_sem_zone_symbol_suchen(system, bis_text(SCHLÜSSELWORT_WAHR), false);
    semantik->typen.symbol_unwahr = spf_sem_zone_symbol_suchen(system, bis_text(SCHLÜSSELWORT_UNWAHR), false);
    semantik->typen.symbol_nichts = spf_sem_zone_symbol_suchen(system, bis_text(SCHLÜSSELWORT_NICHTS), false);
}

void
sem_standardwerte_herkunft_merken(SYN_knoten_t* routine_dekl, SEM_zone_t* zone)
{
    if (routine_dekl == NULL || routine_dekl->deklaration == NULL) return;
    SYN_knoten_t* routine = routine_dekl->deklaration->routine.ausdruck;
    if (routine == NULL || routine->ausdruck == NULL) return;

    BIS_feld_t parameter = routine->ausdruck->routine.parameter;
    for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(parameter, i);
        if (p != NULL && p->deklaration != NULL && Ausdruck_Gültig(p->deklaration->initialisierung) &&
            p->deklaration->initialisierung->herkunft_zone == NULL)
        {
            p->deklaration->initialisierung->herkunft_zone = zone;
        }
    }
}

static void
sem_routine_signatur_vorbereiten(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    if (symbol == NULL || symbol->datentyp == NULL || knoten == NULL)
    {
        return;
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT)
    {
        return;
    }

    Syn_Ausdruck* routine = SynDekl(knoten)->routine.ausdruck;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return;
    }

    if (routine->ausdruck->routine.prägung_benannt)
    {
        sem_prägung_deklaration_aufbauen(speicher, semantik, knoten);
        if (symbol->datentyp != datentyp)
        {
            return; // gemeldet
        }
    }
    // Eine geprägte Routine sieht die Namen ihres Ziels, nicht die ihrer eigenen Datei
    SEM_zone_t* vorher_global = semantik->global;
    if (routine->ausdruck->routine.heimat_zone != NULL)
    {
        semantik->global = routine->ausdruck->routine.heimat_zone;
    }

    if (symbol->zone == NULL)
    {
        symbol->zone = spf_sem_zone(speicher, symbol->name, semantik->global);
    }
    if (!symbol->zone->ist_lambda)
    {
        symbol->zone->über = semantik->global;
    }
    sem_standardwerte_herkunft_merken(knoten, semantik->global);

    BIS_feld_t parameter_liste = routine->ausdruck->routine.parameter;
    g32 anzahl_parameter = bis_feld_anzahl(parameter_liste);

    SEM_zone_t* vorher_zone = semantik->zone;
    sem_zone_betreten(speicher, semantik, symbol->zone);
    Syn_Deklaration* vorheriger = NULL;
    w32 vorheriger_fehlerhaft = false;
    for (g32 i = 0; i < anzahl_parameter; ++i)
    {
        Syn_Deklaration* p = bis_feld_zgr_element(parameter_liste, i);
        g32 meldungen_vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);
        // `a, b | T`: Fehler im gemeinsamen Typ oder Standardwert stehen schon beim ersten Namen
        w32 schon_gemeldet = p->deklaration->ist_weiterer_name && vorheriger != NULL && vorheriger_fehlerhaft;
        if (syn_parameter_ist_c_variadisch(p))
        {
            // `name | ...`: kein Parameter im Sinne der Typen; nur in fremden Routinen erlaubt
            if (!SynDekl(knoten)->ist_fremd)
            {
                spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, p->spanne,
                    bis_text("'name | ...' ist nur in Routinen eines 'fremd'-Blocks erlaubt."));
            }
            datentyp->ist_c_variadisch = true;
            p->datentyp = semantik->typen.ungültig;
            Syn_Ausdruck* rest = bis_feld_zgr_element(p->deklaration->namen, 0);
            sem_verweis_auf(semantik, SynAusdr_Text(rest).wert, rest->spanne, rest->spanne, SPF_NAME_PARAMETER, NULL);
            continue;
        }
        if (schon_gemeldet)
        {
            p->deklaration->initialisierung = vorheriger->deklaration->initialisierung;
        }
        SEM_datentyp_t* p_dt = schon_gemeldet
            ? vorheriger->datentyp
            : sem_spezifizierung_analysieren(speicher, semantik, SynDekl(p)->spezifizierung);

        if (schon_gemeldet)
        {
            // Typ und Standardwert vom vorigen Namen übernommen
        }
        else if (!Datentyp_Gültig(p_dt))
        {
            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, p->spanne);
            p_dt = semantik->typen.ungültig;
        }
        else if (Symbol_Gültig(p_dt->symbol))
        {
            sem_datentyp_abschließen(speicher, semantik, p_dt->symbol, p_dt, false);
        }

        Syn_Ausdruck* p_init = p->deklaration->initialisierung;
        if (Ausdruck_Gültig(p_init) && !schon_gemeldet)
        {
            sem_ausdruck_analysieren(speicher, semantik, p_init, p_dt);
            if (Datentyp_Gültig(p_dt) && Datentyp_Gültig(p_init->datentyp) &&
                !sem_wert_passt(speicher, semantik, p_dt, p_init))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, p_init->spanne, p_dt, p_init->datentyp);
            }
        }

        vorheriger_fehlerhaft = schon_gemeldet ||
            bis_feld_anzahl(semantik->diagnostik->meldungen) > meldungen_vorher;
        vorheriger = p;

        Syn_Ausdruck* name_knoten = bis_feld_zgr_element(p->deklaration->namen, 0);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;

        // Funktionsparameter sind standardmaessig unveraenderlich (nur lesbar)
        SEM_symbol_t parameter_symbol = sem_symbol_datentyp(
            speicher, p->spanne, SYM_KONSTANTE, SYM_BEHANDELT, name, p_dt);
        parameter_symbol.ist_parameter = true;
        SEM_symbol_t* p_sym = sem_registrieren_symbol(
            speicher, semantik, symbol->zone, parameter_symbol.name, &parameter_symbol);

        if (!p_sym)
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                speicher, semantik->diagnostik, p->spanne, parameter_symbol.name);
        }

        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.parameter, &p_dt);
        p->datentyp = p_dt;
        p->symbol = p_sym;
    }

    sem_eingeprägte_vorbereiten(speicher, semantik, symbol->zone, routine);

    if (sem_ist_format_signatur(parameter_liste))
    {
        for (g32 i = anzahl_parameter - 2; i < anzahl_parameter; ++i)
        {
            Syn_Deklaration* p = bis_feld_zgr_element(parameter_liste, i);
            if (p->symbol != NULL)
            {
                p->symbol->format_rolle = i == anzahl_parameter - 2 ? 1 : 2;
            }
        }
    }

    SEM_datentyp_t* rückgabe = semantik->typen.einheit;
    BIS_feld_t syn_rückgaben = SynAusdr_Routine(routine).rückgaben;
    g32 r_anz = bis_feld_anzahl(syn_rückgaben);

    if (r_anz > 0)
    {
        for (g32 r = 0; r < r_anz; ++r)
        {
            SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(syn_rückgaben, r);
            SEM_datentyp_t* r_dt = sem_spezifizierung_analysieren(speicher, semantik, re->spezifizierung);
            if (!Datentyp_Gültig(r_dt))
            {
                spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, re->spanne);
                r_dt = semantik->typen.ungültig;
            }
            else if (Symbol_Gültig(r_dt->symbol))
            {
                sem_datentyp_abschließen(speicher, semantik, r_dt->symbol, r_dt, false);
            }

            bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.rückgaben, &r_dt);
            bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.rückgabe_namen, &re->name);

            // Standardwert: steht zur Erstellungszeit fest, `ergo` darf die Rückgabe dann auslassen
            SYN_knoten_t* standard = NULL;
            if (Ausdruck_Gültig(re->standard))
            {
                sem_ausdruck_analysieren(speicher, semantik, re->standard, r_dt);
                if (Datentyp_Gültig(r_dt) && Datentyp_Gültig(re->standard->datentyp) &&
                    !sem_wert_passt(speicher, semantik, r_dt, re->standard))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, re->standard->spanne, r_dt, re->standard->datentyp);
                }
                else if (!sem_ist_erstellungszeit_wert(semantik, re->standard))
                {
                    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, re->standard->spanne,
                        bis_text("Der Standardwert einer Rückgabe muss zur Erstellungszeit feststehen."));
                }
                else
                {
                    standard = re->standard;
                }
            }
            bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.rückgabe_standards, &standard);

            // Der Name ist keine Variable; er dient der Dokumentation und `ergo name = …`
            if (re->name.größe > 0)
            {
                for (g32 v = 0; v < r; ++v)
                {
                    SYN_rückgabe_eintrag_t* vorher = bis_feld_zgr_element(syn_rückgaben, v);
                    if (bis_text_ist_gleich(vorher->name, re->name))
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, re->spanne, re->name);
                        break;
                    }
                }
                sem_verweis_auf(semantik, re->name, re->spanne, re->spanne, SPF_NAME_VARIABLE, NULL);
            }
        }

        rückgabe = *(SEM_datentyp_t**)bis_feld_zgr_element(datentyp->routine.rückgaben, 0);
    }
    else if (Spezifizierung_Gültig(SynAusdr_Routine(routine).rückgabe))
    {
        rückgabe = sem_spezifizierung_analysieren(speicher, semantik, SynAusdr_Routine(routine).rückgabe);
        if (rückgabe == NULL)
        {
            rückgabe = semantik->typen.ungültig;
        }
        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.rückgaben, &rückgabe);
        BIS_text_t leer = bis_text("");
        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.rückgabe_namen, &leer);
        SYN_knoten_t* kein_standard = NULL;
        bis_feld_zgr_hinzufügen(speicher, &datentyp->routine.rückgabe_standards, &kein_standard);
    }

    datentyp->routine.rückgabe = rückgabe;
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    datentyp->ist_abgeschlossen = true;

    semantik->zone = vorher_zone;
    semantik->global = vorher_global;
}

static void
sem_routine_signaturen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        Syn_Deklaration* knoten = anweisung->anweisung->deklaration.deklaration;
        if (knoten == NULL || knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            continue;
        }
        if (bis_feld_anzahl(knoten->deklaration->generik_parameter) > 0)
        {
            continue;
        }

        SEM_symbol_t* symbol = knoten->deklaration->symbol;
        if (symbol != NULL)
        {
            sem_routine_signatur_vorbereiten(speicher, semantik, symbol, knoten);
        }
    }
}

static void
sem_vertrag_oder_alias_vorbereiten(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* dekl)
{
    if (dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS &&
        bis_feld_anzahl(dekl->deklaration->generik_parameter) == 0 &&
        dekl->deklaration->symbol != NULL)
    {
        SEM_symbol_t* sym = dekl->deklaration->symbol;
        if (sym->status == SYM_UNBEHANDELT)
        {
            sym->status = SYM_IN_BEHANDLUNG;
            sem_alias_auflösen(speicher, semantik, sym, dekl->deklaration->typ_alias.ziel);
            dekl->datentyp = sym->datentyp;
        }
    }
    else if (dekl->art == AST_KNOTEN_DEKLARATION_VERTRAG && dekl->deklaration->symbol != NULL)
    {
        sem_vertrag_analysieren(speicher, semantik, dekl->deklaration->symbol, dekl);
        dekl->deklaration->symbol->status = SYM_BEHANDELT;
    }
}

static void
sem_verträge_und_aliase_vorbereiten(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anz = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION) continue;
        SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
        if (dekl != NULL)
        {
            sem_vertrag_oder_alias_vorbereiten(speicher, semantik, dekl);
        }
    }
}

// Platz eines `#umgebung`-Felds im Programm; gleichnamige Deklarationen teilen ihn sich.
// -1: unter diesem Namen steht schon etwas anders Aufgebautes.
static g64
sem_umgebung_platz(
    BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t name, SEM_datentyp_t* dt, SYN_knoten_t* standard,
    SPF_spanne_t spanne)
{
    SEM_umgebung_plan_t* plan = semantik->umgebung_plan;
    for (n64 i = 0; i < bis_sf_anzahl(&plan->felder); ++i)
    {
        SEM_umgebung_feld_t* feld = bis_sf_element(&plan->felder, i);
        if (!bis_text_ist_gleich(feld->name, name))
        {
            continue;
        }
        // Dieselbe Datei kann je Modul eigene Typobjekte liefern: Aufbau und Typname vergleichen
        if (feld->datentyp->art != dt->art || feld->datentyp->größe != dt->größe ||
            feld->datentyp->ausrichtung != dt->ausrichtung ||
            (feld->datentyp->symbol != NULL && dt->symbol != NULL &&
             !bis_text_ist_gleich(feld->datentyp->symbol->name, dt->symbol->name)))
        {
            return -1;
        }
        // Der Importeur wird nach seinen Modulen analysiert: sein Standard gilt
        if (feld->besitzer != semantik)
        {
            SEM_umgebung_feld_t* ersetzt = speicher->Anfordern(speicher, sizeof(SEM_umgebung_feld_t));
            *ersetzt = *feld;
            feld->ersetzt = ersetzt;
            feld->besitzer = semantik;
        }
        feld->datentyp = dt;
        feld->standard = standard;
        feld->spanne = spanne;
        return feld->versatz;
    }

    g64 ausrichtung = dt->ausrichtung > 0 ? dt->ausrichtung : 1;
    g64 platz = -1;
    const SPF_fortsetzung_t* fortsetzung = semantik->schöpfer != NULL ? semantik->schöpfer->fortsetzung : NULL;
    if (fortsetzung != NULL)
    {
        plan->größe = plan->größe > fortsetzung->umgebung_größe ? plan->größe : fortsetzung->umgebung_größe;
        for (n64 i = 0; i < bis_sf_anzahl(&fortsetzung->umgebung) && platz < 0; ++i)
        {
            SPF_fortsetzung_platz_t alt = bis_sf_wert(&fortsetzung->umgebung, i);
            // Größer geworden (die Datei hat sich geändert): es braucht einen neuen Platz
            platz = bis_text_ist_gleich(alt.name, name) && alt.größe >= dt->größe ? alt.versatz : -1;
        }
    }
    SEM_umgebung_feld_t neu = {
        .name = name,
        .versatz = platz >= 0 ? platz : sem_datentyp_ausrichten(plan->größe, ausrichtung),
        .datentyp = dt,
        .standard = standard,
        .spanne = spanne,
        .besitzer = semantik,
    };
    if (ausrichtung > plan->ausrichtung)
    {
        plan->ausrichtung = ausrichtung;
    }
    plan->größe = platz >= 0 ? plan->größe : neu.versatz + dt->größe;
    bis_sf_hinzufügen(speicher, &plan->felder, neu);
    return neu.versatz;
}

// Fester Platz von `#umgebung speicherwirt` und `#umgebung temp_speicherwirt` der Standardbibliothek,
// sonst -1. In Programmen sind das gewöhnliche Namen (neben std/speicher.sss eine doppelte Eigenschaft).
static g64
sem_umgebung_eingebauter_platz(const SYN_knoten_t* dekl)
{
    if (bis_feld_anzahl(dekl->deklaration->namen) != 1 ||
        !spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&dekl->spanne.von)))
    {
        return -1;
    }
    const SYN_knoten_t* nk = bis_feld_zgr_element(dekl->deklaration->namen, 0);
    BIS_text_t name = nk->ausdruck->bezeichner.wert;
    if (bis_text_ist_gleich(name, bis_text("speicherwirt")))
    {
        return SEM_UMGEBUNG_SPEICHERWIRT_VERSATZ;
    }
    if (bis_text_ist_gleich(name, bis_text("temp_speicherwirt")))
    {
        return SEM_UMGEBUNG_TEMP_SPEICHERWIRT_VERSATZ;
    }
    return -1;
}

// Nimmt ein eingebautes Speicherwirt-Feld samt Anfangswert auf. Eine spätere Deklaration (Prüfwirt
// im Modus »debug«) ersetzt nur den Anfangswert.
static void
sem_umgebung_eingebautes_feld_setzen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* u_dt, SEM_zone_t* u_zone,
    SYN_knoten_t* dekl, g64 versatz)
{
    SYN_knoten_t* nk = bis_feld_zgr_element(dekl->deklaration->namen, 0);
    BIS_text_t name = nk->ausdruck->bezeichner.wert;
    SEM_datentyp_t* dt = sem_spezifizierung_analysieren(speicher, semantik, dekl->deklaration->spezifizierung);
    dekl->datentyp = dt;
    if (sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, u_dt, dt, versatz, name))
    {
        SEM_symbol_t fs = sem_symbol_datentyp(speicher, nk->spanne, SYM_VARIABLE, SYM_BEHANDELT, name, dt);
        sem_registrieren_symbol(speicher, semantik, u_zone, name, &fs);
    }
    sem_verweis_auf(semantik, name, nk->spanne, nk->spanne, SPF_NAME_FELD, dt);

    SEM_umgebung_feld_t neu = {
        .name = name,
        .versatz = versatz,
        .datentyp = dt,
        .standard = dekl->deklaration->initialisierung,
        .spanne = nk->spanne,
        .eingebaut = true,
    };
    SEM_umgebung_plan_t* plan = semantik->umgebung_plan;
    for (n64 i = 0; i < bis_sf_anzahl(&plan->felder); ++i)
    {
        SEM_umgebung_feld_t* feld = bis_sf_element(&plan->felder, i);
        if (bis_text_ist_gleich(feld->name, name))
        {
            *feld = neu;
            return;
        }
    }
    bis_sf_hinzufügen(speicher, &plan->felder, neu);
}

// In einem Modul kann die `Umgebung` noch wachsen, nachdem ein sie enthaltender Typ schon
// ausgelegt ist; seine Versätze wären dann falsch. Dort ist nur ein Zeiger möglich.
static void
sem_umgebung_als_teil_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_t* teil, SPF_spanne_t spanne)
{
    if ((semantik->ist_modul || semantik->umgebung_unfertig) && teil != NULL && teil->ist_umgebung)
    {
        spf_diagnostik_melden_fehler_speicher_sicherheit(
            speicher, semantik->diagnostik, spanne,
            bis_text(semantik->ist_modul
                ? "In einem importierten Modul kann 'Umgebung' nicht Teil eines anderen Typs sein; "
                  "verwende '*Umgebung'."
                : "Ein Typ, der an ein #import übergeben wird, kann 'Umgebung' nicht enthalten; "
                  "verwende '*Umgebung'."));
    }
}

// Felder importierter Module (samt deren Importen), die diese Datei noch nicht selbst hat.
// Eigene Deklarationen haben Vorrang; die Plätze stehen durch den gemeinsamen Plan schon fest.
static void
sem_umgebung_importe_übernehmen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* u_dt, SEM_zone_t* u_zone)
{
    for (n64 m = 0; m < bis_sf_anzahl(&semantik->umgebung_importe); ++m)
    {
        SEM_datentyp_t* quelle = bis_sf_wert(&semantik->umgebung_importe, m);
        for (g32 i = 0; i < bis_feld_anzahl(quelle->schablone.eigenschaften); ++i)
        {
            SEM_datentyp_schablone_eigenschaft_t* feld = bis_feld_zgr_element(quelle->schablone.eigenschaften, i);
            if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, u_dt, feld->datentyp, feld->versatz, feld->name))
            {
                continue;
            }
            // Der Ort der Deklaration bleibt auch im importierenden Modul bekannt
            SPF_spanne_t spanne = spf_spanne();
            for (n64 p = 0; p < bis_sf_anzahl(&semantik->umgebung_plan->felder); ++p)
            {
                const SEM_umgebung_feld_t* geplant = bis_sf_element(&semantik->umgebung_plan->felder, p);
                if (bis_text_ist_gleich(geplant->name, feld->name))
                {
                    spanne = geplant->spanne;
                }
            }
            SEM_symbol_t fs = sem_symbol_datentyp(
                speicher, spanne, SYM_VARIABLE, SYM_BEHANDELT, feld->name, feld->datentyp);
            sem_registrieren_symbol(speicher, semantik, u_zone, feld->name, &fs);
        }
    }
}

static w32 sem_braucht_späten_import(SEM_t* semantik, const SYN_knoten_t* dekl);

// Nimmt die Felder einer eigenen `#umgebung`-Deklaration auf
static void
sem_umgebung_erweiterung_aufnehmen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* u_dt, SEM_zone_t* u_zone, SYN_knoten_t* dekl)
{
    SYN_knoten_t* spez = dekl->deklaration->spezifizierung;
    SYN_knoten_t* init = dekl->deklaration->initialisierung;

    if (!Ausdruck_Gültig(init))
    {
        spf_diagnostik_melden_fehler_speicher_sicherheit(
            speicher, semantik->diagnostik, dekl->spanne,
            bis_text("#umgebung-Erweiterung erfordert einen Standardwert (= ...)."));
    }

    SEM_datentyp_t* fdt = NULL;
    if (Spezifizierung_Gültig(spez))
    {
        fdt = sem_spezifizierung_analysieren(speicher, semantik, spez);
        if (Datentyp_Gültig(fdt) && fdt->symbol != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, fdt->symbol, fdt, false);
        }
    }

    // Ohne Typangabe bestimmt der Standard den Typ und muss sofort analysiert werden.
    // Mit Typangabe folgt er nach den Signaturen (sem_umgebung_standardwerte_analysieren).
    if (Ausdruck_Gültig(init) && !Spezifizierung_Gültig(spez))
    {
        sem_ausdruck_analysieren(speicher, semantik, init, NULL);
        fdt = sem_typ_konkretisieren(semantik, init->datentyp);
    }

    if (!Datentyp_Gültig(fdt))
    {
        fdt = semantik->typen.ungültig;
    }
    dekl->datentyp = fdt;

    g32 n_anz = bis_feld_anzahl(dekl->deklaration->namen);
    for (g32 ni = 0; ni < n_anz; ++ni)
    {
        SYN_knoten_t* nk = bis_feld_zgr_element(dekl->deklaration->namen, ni);
        BIS_text_t fn = nk->ausdruck->bezeichner.wert;
        if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, u_dt, fdt, 0, fn))
        {
            spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                speicher, semantik->diagnostik, nk->spanne, fn);
            continue;
        }
        g64 platz = sem_umgebung_platz(speicher, semantik, fn, fdt, init, nk->spanne);
        if (platz < 0)
        {
            char puffer[256];
            snprintf(puffer, sizeof(puffer),
                "#umgebung-Feld '%.*s' ist in einer anderen Datei des Programms mit anderem Typ deklariert.",
                (int)fn.größe, (const char*)fn.daten);
            g64 länge = (g64)strlen(puffer);
            char* meldung = speicher->Anfordern(speicher, länge + 1);
            memcpy(meldung, puffer, (size_t)länge + 1);
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, nk->spanne, bis_text(meldung));
            continue;
        }
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(
            u_dt->schablone.eigenschaften, bis_feld_anzahl(u_dt->schablone.eigenschaften) - 1);
        e->versatz = platz;
        SEM_symbol_t fs = sem_symbol_datentyp(speicher, nk->spanne, SYM_VARIABLE, SYM_BEHANDELT, fn, fdt);
        sem_registrieren_symbol(speicher, semantik, u_zone, fn, &fs);
        sem_verweis_auf(semantik, fn, nk->spanne, nk->spanne, SPF_NAME_FELD, fdt);
    }
}

// Alle Sichten sind so groß wie die ganze `umgebung`, damit Kopien vollständig bleiben
static void
sem_umgebung_größe_angleichen(SEM_umgebung_plan_t* plan)
{
    for (n64 i = 0; i < bis_sf_anzahl(&plan->typen); ++i)
    {
        SEM_datentyp_t* sicht = bis_sf_wert(&plan->typen, i);
        sicht->ausrichtung = plan->ausrichtung;
        sicht->größe = sem_datentyp_ausrichten(plan->größe, plan->ausrichtung);
    }
}

// Was auf Importe mit Typargumenten warten musste (semantik_import.c): eigene Felder und die jener Module
static void
sem_umgebung_nachholen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    SEM_datentyp_t* u_dt = semantik->umgebung_typ;
    SEM_zone_t* u_zone = semantik->umgebung_typ_symbol->zone;
    for (g32 i = 0; i < bis_feld_anzahl(semantik->umgebung_erweiterungen); ++i)
    {
        SYN_knoten_t* dekl = bis_feld_zgr_element(semantik->umgebung_erweiterungen, i);
        if (dekl != NULL && dekl->deklaration != NULL && dekl->datentyp == NULL)
        {
            sem_umgebung_erweiterung_aufnehmen(speicher, semantik, u_dt, u_zone, dekl);
        }
    }
    sem_umgebung_importe_übernehmen(speicher, semantik, u_dt, u_zone);
    sem_umgebung_größe_angleichen(semantik->umgebung_plan);
}

static void
sem_umgebung_typ_synthetisieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    if (semantik == NULL) return;

    // Pruefen, ob bereits synthetisiert
    if (semantik->umgebung_typ != NULL) return;

    SEM_datentyp_t* u_dt = sem_datentyp_schablone(speicher, NULL);
    SEM_zone_t* u_zone = spf_sem_zone(speicher, bis_text("Umgebung"), semantik->global);

    SEM_symbol_t u_sym_wert = sem_symbol_datentyp(
        speicher, spf_spanne(), SYM_DATENTYP, SYM_BEHANDELT, bis_text("Umgebung"), u_dt);
    u_sym_wert.zone = u_zone;
    SEM_symbol_t* u_sym = sem_registrieren_symbol(speicher, semantik, semantik->global, u_sym_wert.name, &u_sym_wert);
    if (u_sym == NULL)
    {
        u_sym = spf_sem_zone_symbol_suchen(semantik->global, bis_text("Umgebung"), false);
        if (u_sym != NULL && u_sym->datentyp != NULL)
        {
            semantik->umgebung_typ = u_sym->datentyp;
            semantik->umgebung_typ_symbol = u_sym;
            return;
        }
    }
    u_dt->symbol = u_sym;

    g64 versatz = 0;
    u_dt->ist_umgebung = true;

    // 1. Eingebautes Feld: thread_index | n32
    {
        SEM_datentyp_t* t_dt = semantik->typen.n32;
        g64 a = t_dt->ausrichtung > 0 ? t_dt->ausrichtung : 4;
        versatz = sem_datentyp_ausrichten(versatz, a);
        sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, u_dt, t_dt, versatz, bis_text("thread_index"));
        SEM_symbol_t fs = sem_symbol_datentyp(speicher, spf_spanne(), SYM_VARIABLE, SYM_BEHANDELT, bis_text("thread_index"), t_dt);
        sem_registrieren_symbol(speicher, semantik, u_zone, fs.name, &fs);
    }

    // 2. Eingebaute Speicherwirt-Felder, sobald std/speicher.sss sie deklariert. Der Vertrag allein
    //    (std/kern.sss) genügt nicht, ohne Anfangswert wären die Felder leere Zeiger.
    g32 erw_anz = bis_feld_anzahl(semantik->umgebung_erweiterungen);
    for (g32 i = 0; i < erw_anz; ++i)
    {
        SYN_knoten_t* dekl = bis_feld_zgr_element(semantik->umgebung_erweiterungen, i);
        if (dekl == NULL || dekl->deklaration == NULL) continue;
        g64 platz = sem_umgebung_eingebauter_platz(dekl);
        if (platz >= 0)
        {
            sem_umgebung_eingebautes_feld_setzen(speicher, semantik, u_dt, u_zone, dekl, platz);
        }
    }

    // 3. Benutzerdefinierte #umgebung-Erweiterungen
    for (g32 i = 0; i < erw_anz; ++i)
    {
        SYN_knoten_t* dekl = bis_feld_zgr_element(semantik->umgebung_erweiterungen, i);
        if (dekl == NULL || dekl->deklaration == NULL || sem_umgebung_eingebauter_platz(dekl) >= 0) continue;
        if (!sem_braucht_späten_import(semantik, dekl))
        {
            sem_umgebung_erweiterung_aufnehmen(speicher, semantik, u_dt, u_zone, dekl);
        }
    }

    sem_umgebung_importe_übernehmen(speicher, semantik, u_dt, u_zone);

    u_dt->status = SPF_DATENTYP_STATUS_BEHANDELT;
    u_dt->ist_abgeschlossen = true;

    bis_sf_hinzufügen(speicher, &semantik->umgebung_plan->typen, u_dt);
    sem_umgebung_größe_angleichen(semantik->umgebung_plan);

    semantik->umgebung_typ = u_dt;
    semantik->umgebung_typ_symbol = u_sym;

    // Implizite schreibgeschuetzte Variable `umgebung | Umgebung` in der globalen Zone registrieren
    if (spf_sem_zone_symbol_suchen(semantik->global, bis_text(SCHLÜSSELWORT_UMGEBUNG), false) == NULL)
    {
        SEM_symbol_t us = sem_symbol_datentyp(
            speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, bis_text(SCHLÜSSELWORT_UMGEBUNG), u_dt);
        us.ist_parameter = true;
        us.ist_umgebung = true;
        semantik->umgebung_symbol = sem_registrieren_symbol(speicher, semantik, semantik->global, us.name, &us);
    }
}

// Standardwerte der `#umgebung`-Felder mit angegebenem Typ: erst nach den Signaturen und impls,
// damit sie Routinen aufrufen und `*dyn Vertrag` bilden können
static void
sem_umgebung_standardwerte_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->umgebung_erweiterungen); ++i)
    {
        SYN_knoten_t* dekl = bis_feld_zgr_element(semantik->umgebung_erweiterungen, i);
        if (dekl == NULL || dekl->deklaration == NULL) continue;
        SYN_knoten_t* init = dekl->deklaration->initialisierung;
        if (!Ausdruck_Gültig(init) || !Spezifizierung_Gültig(dekl->deklaration->spezifizierung) ||
            !Datentyp_Gültig(dekl->datentyp))
        {
            continue;
        }

        sem_ausdruck_analysieren(speicher, semantik, init, dekl->datentyp);
        sem_closure_global_prüfen(speicher, semantik, init);
        if (Datentyp_Gültig(init->datentyp) &&
            !sem_wert_passt(speicher, semantik, dekl->datentyp, init))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, init->spanne, dekl->datentyp, init->datentyp);
        }
    }
}

SEM_t*
sem_neu(BIS_speicher_t* speicher, SYN_asb_t* asb, SEM_zone_t* system, SEM_zone_t* global)
{
    SEM_t* erg = speicher->Anfordern(speicher, sizeof(SEM_t));
    sem_init(speicher, erg, asb, system, global);
    return erg;
}

void
sem_init(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_asb_t* asb,
    SEM_zone_t* system,
    SEM_zone_t* global)
{
    semantik->asb = asb;
    semantik->system = system;
    semantik->global = global;
    semantik->zone = semantik->global;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->hauptmethode = NULL;
    semantik->globale_anweisungen = NULL;
    semantik->adresse_operand = NULL;
    semantik->markierung_index = 0;
    semantik->markierungen = bis_stapel(speicher, sizeof(BIS_paar_text_t));
    semantik->weiche_kontext = NULL;
    semantik->aktuelle_routine_rückgabe = NULL;
    semantik->aktuelle_routine_typ = NULL;
    semantik->lambda_ohne_rückgabe = NULL;
    semantik->prägung_tiefe = 0;
    semantik->ergebnis_mit_typen = false;
    semantik->aufruf_basis = NULL;
    semantik->fehlt = 0;
    semantik->fehlt_ab = 0;
    semantik->anpassungen = NULL;
    semantik->anpassung_zu_tief = false;
    semantik->anpassung_grund = bis_text("");
    semantik->argumente_vorab = 0;
    semantik->aktuelle_vorlage = NULL;
    semantik->beschriftet_aufrufe = false;
    semantik->aktuelles_ego_typ = NULL;
    semantik->aktuelles_impl = NULL;
    bis_sf_init(&semantik->impls);
    bis_sf_init(&semantik->monomorph_typen);
    bis_sf_init(&semantik->monomorph_routinen);
    semantik->monomorph_typen_cache = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, semantik->monomorph_typen_cache, 32);
    semantik->einzelne_methoden = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, semantik->einzelne_methoden, 16);
    semantik->aufgeschoben = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    semantik->aufgeschoben_erledigt = 0;
    semantik->c_signaturen = bis_feld_zgr(speicher, sizeof(SEM_c_signatur_t));
    semantik->annahmen = bis_feld_zgr(speicher, sizeof(SEM_annahme_t));
    semantik->layout_tiefe = 0;
    semantik->impl_rumpf_tiefe = 0;
    semantik->impl_nachholen = false;
    semantik->hinter_zeiger = false;
    semantik->monomorph_routinen_cache = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, semantik->monomorph_routinen_cache, 32);
    semantik->monomorph_impl_cache = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, semantik->monomorph_impl_cache, 32);
    semantik->umgebung_typ = NULL;
    semantik->umgebung_typ_symbol = NULL;
    semantik->umgebung_symbol = NULL;
    semantik->verzeichnis = NULL;
    semantik->umgebung_erweiterungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));

    // Importierte Module bekommen den Plan des Importeurs zugewiesen
    semantik->umgebung_plan = speicher->Anfordern(speicher, sizeof(SEM_umgebung_plan_t));
    bis_sf_init(&semantik->umgebung_plan->felder);
    bis_sf_init(&semantik->umgebung_plan->typen);
    semantik->umgebung_plan->größe = SEM_UMGEBUNG_EINGEBAUT_GRÖSSE;
    semantik->umgebung_plan->ausrichtung = 8;
    bis_sf_init(&semantik->umgebung_importe);
    bis_sf_init(&semantik->offene_importe);
    bis_sf_init(&semantik->späte_importe);
    semantik->umgebung_unfertig = false;
    semantik->typgeber = NULL;
    semantik->typgeber_argumente = NULL;
    semantik->urbild = NULL;
    semantik->geber_tiefe = 0;
    semantik->rümpfe_geprüft = false;
    semantik->schranken_diagnostik = NULL;
    semantik->ist_modul = false;
    semantik->modul = NULL;
    semantik->unentschieden = false;
    semantik->in_definitionsprüfung = 0;

    sem_basis_typen_laden(speicher, semantik, system);
}

static void
sem_globale_mit_registrieren(BIS_speicher_t* speicher, SEM_t* semantik);
static void
sem_globale_mit_typen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_mit_stufe_e stufe);
static w32 sem_hat_typparameter(const SEM_t* semantik);
static void sem_offener_import_merken(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* knoten, SPF_modul_t* modul);
static w32 sem_späten_import_vormerken(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* anweisung);
static w32 sem_impl_vorhanden(SEM_t* semantik, const SEM_impl_eintrag_t* imp);
static w32 sem_typen_übergeben(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 hat_typparameter);
static void
sem_einbettung_alle_methoden_prüfen(BIS_speicher_t* speicher, SEM_t* semantik);

static void sem_konstante_registrieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* dekl_knoten);
static void sem_konstanten_registrieren(BIS_speicher_t* speicher, SEM_t* semantik);
static void sem_fremd_prüfen(BIS_speicher_t* speicher, SEM_t* semantik);
static w32 sem_datentyp_ist_rückruf(const SEM_datentyp_t* dt);
static void sem_export_prüfen(BIS_speicher_t* speicher, SEM_t* semantik);

// Meldet nach der Semantik jede Deklaration auf oberster Ebene und jede Methode (Werkbank 2b)
static void
sem_deklarationen_melden(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    if (!spf_schöpfer_hat_empfänger(schöpfer) || semantik == NULL || semantik->asb == NULL)
    {
        return;
    }

    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        SYN_knoten_t* k = anw->anweisung->deklaration.deklaration;
        if (k == NULL || (k->art != AST_KNOTEN_DEKLARATION_SCHABLONE &&
            k->art != AST_KNOTEN_DEKLARATION_VEREINIGUNG &&
            k->art != AST_KNOTEN_DEKLARATION_VARIANTE &&
            k->art != AST_KNOTEN_DEKLARATION_VERTRAG &&
            k->art != AST_KNOTEN_DEKLARATION_ROUTINE))
        {
            continue;
        }
        SYN_knoten_t* r = k->art == AST_KNOTEN_DEKLARATION_ROUTINE ? k->deklaration->routine.ausdruck : NULL;
        if (r != NULL && r->ausdruck != NULL && r->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
        {
            continue;
        }
        SEM_symbol_t* sym = k->deklaration->symbol;
        BIS_text_t name = bis_text("");
        if (bis_feld_anzahl(k->deklaration->namen) > 0)
        {
            SYN_knoten_t* nk = bis_feld_zgr_element(k->deklaration->namen, 0);
            if (nk != NULL && nk->ausdruck != NULL)
            {
                name = SynAusdr_Text(nk).wert;
            }
        }
        if (sym == NULL && name.größe > 0)
        {
            sym = spf_sem_zone_symbol_suchen(semantik->global, name, false);
        }
        if (sym == NULL || sym->datentyp == NULL)
        {
            continue;
        }
        g32 zeile = 0;
        if (spf_stelle_text(&k->spanne.von).daten != NULL && spf_stelle_text(&k->spanne.von).größe > 0)
        {
            zeile = spf_quelle_position_aus_text(spf_stelle_text(&k->spanne.von), k->spanne.von.versatz).zeile;
        }
        w32 generisch = sym->datentyp->ist_generisch_vorlage ||
            bis_feld_anzahl(k->deklaration->generik_parameter) > 0;
        SPF_ereignis_t ev = {
            .art = SPF_EREIGNIS_ART_DEKLARATION,
            .quelle = spf_stelle_datei(&k->spanne.von),
            .deklaration = {
                .semantik = semantik,
                .datentyp = sym->datentyp,
                .symbol = sym,
                .knoten = k,
                .name = name.größe > 0 ? name : sym->name,
                .zeile = zeile,
                .generisch = generisch,
                .ist_methode = false,
            },
        };
        if (spf_schöpfer_ereignis_melden(schöpfer, &ev) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return;
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->verworfen || imp->ist_generisch_vorlage || imp->ziel_typ == NULL)
        {
            continue;
        }
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
            SYN_knoten_t* k = me->deklaration;
            SEM_symbol_t* sym = me->symbol;
            if (k == NULL && sym == NULL)
            {
                continue;
            }
            SYN_knoten_t* r = k != NULL && k->art == AST_KNOTEN_DEKLARATION_ROUTINE
                ? k->deklaration->routine.ausdruck : NULL;
            if (r != NULL && r->ausdruck != NULL && r->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
            {
                continue;
            }
            g32 zeile = 0;
            BIS_text_t datei = bis_text("");
            if (k != NULL)
            {
                datei = spf_stelle_datei(&k->spanne.von);
                if (spf_stelle_text(&k->spanne.von).daten != NULL && spf_stelle_text(&k->spanne.von).größe > 0)
                {
                    zeile = spf_quelle_position_aus_text(spf_stelle_text(&k->spanne.von), k->spanne.von.versatz).zeile;
                }
            }
            w32 generisch = sym == NULL || sym->datentyp == NULL || sym->datentyp->ist_generisch_vorlage ||
                (k != NULL && bis_feld_anzahl(k->deklaration->generik_parameter) > 0);
            SPF_ereignis_t ev = {
                .art = SPF_EREIGNIS_ART_DEKLARATION,
                .quelle = datei,
                .deklaration = {
                    .semantik = semantik,
                    .datentyp = sym != NULL ? sym->datentyp : NULL,
                    .symbol = sym,
                    .knoten = k,
                    .name = me->name,
                    .zeile = zeile,
                    .generisch = generisch,
                    .ist_methode = true,
                },
            };
            if (spf_schöpfer_ereignis_melden(schöpfer, &ev) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
                spf_schöpfer_ist_abgebrochen(schöpfer))
            {
                return;
            }
        }
    }
}

void
sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode)
{
    BIS_text_t quelle = (semantik != NULL && !semantik->ist_modul && schöpfer != NULL &&
                         schöpfer->semantik_quelle.größe > 0)
        ? schöpfer->semantik_quelle
        : (semantik != NULL && semantik->asb != NULL)
        ? semantik->asb->dateiname
        : bis_text("");
    if (semantik != NULL)
    {
        semantik->schöpfer = schöpfer;
    }

    if (spf_schöpfer_semantik_begonnen(schöpfer, quelle, semantik, semantik != NULL ? semantik->asb : NULL,
            semantik != NULL ? semantik->diagnostik : NULL) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return;
    }

    // Eingespeiste Quelltexte (z. B. durch Hooks in SEMANTIK_ANALYSE_BEGONNEN) in globale Zone uebernehmen
    if (semantik != NULL && semantik->asb != NULL && spf_schöpfer_hat_offene_einspeisungen(schöpfer))
    {
        spf_schöpfer_eingespeiste_quelltexte_verarbeiten(schöpfer, semantik->asb, semantik->diagnostik);
        if (spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return;
        }
    }

    // Pass 0: eingebaute Konstanten, dann `#wenn` und `Name || …` auflösen
    sem_vorspann_registrieren(schöpfer, semantik->system);
    spf_bedingt_auflösen(schöpfer, semantik);
    // Standardtypen stehen erst später fest
    w32 hat_typparameter = sem_hat_typparameter(semantik);
    if (!hat_typparameter && !spf_modul_ausprägung_eintragen(schöpfer, semantik))
    {
        spf_schöpfer_semantik_beendet(schöpfer, quelle, semantik, semantik->asb, semantik->diagnostik);
        return;
    }

    // Pass 1: Importe; die mit Typargumenten werden nur vorgemerkt
    sem_importe_registrieren(schöpfer, semantik);
    sem_importierte_dateien_auslassen(schöpfer, semantik);
    // Pass 2: Alle Top-Level-Deklarationen registrieren
    sem_deklarationen_registrieren(schöpfer->pspeicher, semantik);
    sem_konstanten_registrieren(schöpfer->pspeicher, semantik);
    // Pass 2+: »mit« auf Dateiebene (Typen aus Modulen müssen vor den Signaturen sichtbar sein)
    sem_globale_mit_registrieren(schöpfer->pspeicher, semantik);
    // Pass 2++: Typparameter des Moduls und Importe, denen dieses Programm Typen übergibt
    if ((hat_typparameter || bis_sf_anzahl(&semantik->späte_importe) > 0)
        && !sem_typen_übergeben(schöpfer, semantik, hat_typparameter))
    {
        spf_schöpfer_semantik_beendet(schöpfer, quelle, semantik, semantik->asb, semantik->diagnostik);
        return;
    }
    // Signaturen lassen generische Ausprägungen entstehen. Deren Methodenrümpfe warten, bis alle `impl`
    // erfasst sind: `-> Tabelle[K; W]` braucht sonst `impl MitStreuung für K`, bevor es da ist (sss-1j7)
    semantik->impl_vorbereitungen += 1;
    // Pass 2a: Typ-Aliase & Vertraege aufloesen
    sem_verträge_und_aliase_vorbereiten(schöpfer->pspeicher, semantik);
    // Pass 2a+: Umgebung-Schablone synthetisieren
    sem_umgebung_typ_synthetisieren(schöpfer->pspeicher, semantik);
    // Pass 2a++: `Name || #prägen …` aus dem Ziel aufbauen
    sem_prägungen_aufbauen(schöpfer->pspeicher, semantik);
    // Pass 2a+++: Fälle aus `mit Farbe.` auf Dateiebene; was am `impl` hängt, folgt nach den Signaturen
    sem_globale_mit_typen_registrieren(schöpfer->pspeicher, semantik, SEM_MIT_NUR_FÄLLE);
    // Pass 2b: Routine-Signaturen & impl-Signaturen vor Ruempfen aufloesen
    sem_routine_signaturen_analysieren(schöpfer->pspeicher, semantik);
    sem_überladungen_prüfen(schöpfer->pspeicher, semantik);
    sem_alle_impls_vorbereiten(schöpfer->pspeicher, semantik);
    sem_globale_mit_typen_registrieren(schöpfer->pspeicher, semantik, SEM_MIT_NACH_FÄLLEN);
    semantik->impl_vorbereitungen -= 1;
    if (semantik->impl_vorbereitungen == 0 && semantik->impl_ausstehend > 0)
    {
        sem_impl_ausstehende_analysieren(schöpfer->pspeicher, semantik);
    }
    sem_umgebung_standardwerte_analysieren(schöpfer->pspeicher, semantik);
    // Pass 2b+: Methodennamen eingebetteter Schablonen prüfen
    sem_einbettung_alle_methoden_prüfen(schöpfer->pspeicher, semantik);
    // Pass 3: Symbole, Ruempfe & impl-Methoden analysieren
    sem_symbole_analysieren(schöpfer->pspeicher, semantik, mit_hauptmethode);
    sem_alle_impls_analysieren(schöpfer->pspeicher, semantik);
    // Pass 4: Offene Datentypen abschliessen
    sem_datentypen_abschließen(schöpfer->pspeicher, semantik);
    sem_selbst_abschluss(schöpfer->pspeicher, semantik);
    // Pass 4+: Fremde Signaturen gegen die C-ABI prüfen (alle Layouts stehen fest)
    sem_fremd_prüfen(schöpfer->pspeicher, semantik);
    sem_export_prüfen(schöpfer->pspeicher, semantik);
    sem_lokale_typen_prüfen(schöpfer->pspeicher, semantik);

    if (mit_hauptmethode)
    {
        if (semantik->hauptmethode == NULL)
        {
            spf_diagnostik_melden_fehler_hauptmethode_fehlt(
                schöpfer->pspeicher, semantik->diagnostik, bis_text(SSS_HAUPTMETHODE));
            sem_super_verträge_prüfen(schöpfer->pspeicher, semantik);
            sem_deklarationen_melden(schöpfer, semantik);
            spf_schöpfer_semantik_beendet(schöpfer, quelle, semantik, semantik->asb, semantik->diagnostik);
            return;
        }

        sem_globale_anweisungen_der_hauptmethode_zuordnen(schöpfer->pspeicher, semantik);
    }
    else
    {
        sem_globale_anweisungen_analysieren(schöpfer->pspeicher, semantik);
    }

    // Erst hier stehen auch die Ausprägungen aus globalen Anweisungen fest
    sem_super_verträge_prüfen(schöpfer->pspeicher, semantik);
    sem_annahmen_prüfen(schöpfer->pspeicher, semantik);
    sem_deklarationen_melden(schöpfer, semantik);
    spf_schöpfer_semantik_beendet(schöpfer, quelle, semantik, semantik->asb, semantik->diagnostik);
}

// Derselbe `impl`, oder eine Ausprägung derselben Vorlage, die ein anderes Modul angelegt hat
static w32
sem_impl_vorhanden(SEM_t* semantik, const SEM_impl_eintrag_t* imp)
{
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        const SEM_impl_eintrag_t* da = bis_sf_element(&semantik->impls, i);
        if (da->ziel_typ == imp->ziel_typ && (da->deklaration == imp->deklaration
                || (da->vorlage != NULL && da->vorlage == imp->vorlage && !da->verworfen && !imp->verworfen)
                || (da->geerbt_feld.größe > 0 && imp->geerbt_feld.größe > 0 && da->vertrag_typ == imp->vertrag_typ)))
        {
            return true;
        }
    }
    return false;
}

// impl-Blöcke und im Modul entstandene Generik-Ausprägungen gelten auch beim Importeur: ohne sie
// wären Methoden importierter Typen unbekannt und ihre Rümpfe würden nicht übersetzt
static void
sem_import_impls_übernehmen(BIS_speicher_t* speicher, SEM_t* semantik, SPF_modul_t* modul)
{
    if (modul == NULL || modul->semantik == NULL || modul->semantik == semantik)
    {
        return;
    }
    SEM_t* quelle = modul->semantik;

    // Die `#umgebung`-Felder des Moduls werden auch beim Importeur sichtbar
    if (quelle->umgebung_typ != NULL)
    {
        bis_sf_hinzufügen(speicher, &semantik->umgebung_importe, quelle->umgebung_typ);
    }

    n64 anzahl = bis_sf_anzahl(&quelle->impls);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SEM_impl_eintrag_t* eintrag = bis_sf_element(&quelle->impls, i);
        if (!sem_impl_vorhanden(semantik, eintrag))
        {
            SEM_impl_eintrag_t* neu = bis_sf_anfügen(speicher, &semantik->impls);
            *neu = *eintrag;
        }
    }

    anzahl = bis_sf_anzahl(&quelle->monomorph_typen);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SEM_monomorph_typ_t* eintrag = bis_sf_element(&quelle->monomorph_typen, i);
        if (eintrag->datentyp == NULL)
        {
            continue;
        }
        if (bis_tabelle_suchen(semantik->monomorph_typen_cache, eintrag->schlüssel) == NULL)
        {
            SEM_monomorph_typ_t* neu = bis_sf_anfügen(speicher, &semantik->monomorph_typen);
            *neu = *eintrag;
            bis_tabelle_setzen(speicher, semantik->monomorph_typen_cache, neu->schlüssel, neu->datentyp);
        }
    }

    anzahl = bis_sf_anzahl(&quelle->monomorph_routinen);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SEM_monomorph_routine_t* eintrag = bis_sf_element(&quelle->monomorph_routinen, i);
        if (eintrag->verworfen)
        {
            continue;
        }
        if (bis_tabelle_suchen(semantik->monomorph_routinen_cache, eintrag->cache_schlüssel) == NULL)
        {
            SEM_monomorph_routine_t* neu = bis_sf_anfügen(speicher, &semantik->monomorph_routinen);
            *neu = *eintrag;
            bis_tabelle_setzen(speicher, semantik->monomorph_routinen_cache, neu->cache_schlüssel, neu);
        }
    }
}

// Zwei Namen für dasselbe Modul, etwa `Kern || #import "std/kern.sss"` in zwei Dateien
static w32
sem_ist_selbes_modul(const SEM_symbol_t* a, const SEM_symbol_t* b)
{
    return a->art == SYM_MODUL && b->art == SYM_MODUL && a->zone == b->zone;
}

static void
sem_import_symbole_übernehmen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SPF_modul_t* modul)
{
    if (modul == NULL || modul->zone == NULL)
    {
        return;
    }
    sem_import_impls_übernehmen(speicher, semantik, modul);

    g32 anzahl_symbole = bis_feld_anzahl(modul->zone->symbole);
    for (g32 i = 0; i < anzahl_symbole; ++i)
    {
        SEM_symbol_t* symbol = spf_sem_symbol_eigenes(bis_feld_zgr_element(modul->zone->symbole, i));
        if (symbol == NULL || symbol->ist_lokal)
        {
            continue; // selbst importiert oder `#lokal`: das behält das Modul für sich
        }
        if (symbol->ist_mit_alias)
        {
            continue; // per »mit« sichtbare Namen werden nicht an Importeure weitergereicht
        }
        if (symbol->name.größe > 0 && symbol->name.daten[0] == '$')
        {
            continue; // vom Ersteller angelegt (`$bindung_0`); jedes Modul zählt für sich
        }
        if (symbol->ist_umgebung || bis_text_ist_gleich(symbol->name, bis_text("Umgebung")))
        {
            continue; // jede Datei hat ihre eigene Sicht auf die eine `umgebung`
        }
        SEM_symbol_t* vorhanden = spf_sem_zone_symbol_suchen(semantik->zone, symbol->name, false);
        if (vorhanden != NULL)
        {
            w32 gleiches_symbol = (vorhanden == symbol) || sem_ist_selbes_modul(vorhanden, symbol) ||
                (vorhanden->art == symbol->art &&
                 vorhanden->datentyp == symbol->datentyp &&
                 vorhanden->zone == symbol->zone &&
                 vorhanden->knoten == symbol->knoten);
            if (gleiches_symbol)
            {
                // Idempotent bei mehrfachem Import desselben gecachten Moduls (Diamant)
                continue;
            }
            if (sem_überladung_importieren(speicher, semantik, vorhanden, symbol))
            {
                continue;
            }
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                speicher, semantik->diagnostik, symbol->spanne, symbol->name);
            continue;
        }

        SEM_symbol_t* eigenes = sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol);
        if (eigenes != NULL)
        {
            eigenes->ist_lokal = true;
            eigenes->ist_lokal_eingebunden = true;
        }
        if (eigenes != NULL && eigenes->ist_überladen)
        {
            // Die Kette gehört dem Modul: eine eigene Überladung des Importeurs darf sie nicht verlängern
            SEM_symbol_t* ende = eigenes;
            for (SEM_symbol_t* s = eigenes->überladung_nächste; s != NULL; s = s->überladung_nächste)
            {
                SEM_symbol_t* kopie = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
                *kopie = *s;
                kopie->ist_lokal = true;
                kopie->ist_lokal_eingebunden = true;
                ende->überladung_nächste = kopie;
                ende = kopie;
            }
        }
    }
}

// Die Namen in `#import "…" { /Name = Wert }` meinen die Parameter des Moduls
static void
sem_import_argumente_verweisen(SEM_t* semantik, const SPF_modul_t* modul, const SYN_knoten_t* argumente)
{
    for (g32 i = 0; argumente != NULL && modul != NULL && modul->zone != NULL &&
            i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(modul->zone, e->name, false);
        if (symbol != NULL)
        {
            sem_verweis(semantik, e->spanne, symbol);
        }
    }
}

// Lädt das Modul eines `#import` und macht es bekannt
static void
sem_import_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik, SYN_knoten_t* anweisung)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    if (anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
    {
        SYN_knoten_t* argumente = anweisung->anweisung->import.argumente;
        SPF_modul_t* modul = spf_modul_importieren(
            schöpfer, semantik, anweisung->anweisung->import.dateiname, argumente, anweisung->spanne);
        sem_import_argumente_verweisen(semantik, modul, argumente);
        sem_import_symbole_übernehmen(speicher, semantik, modul);
        sem_offener_import_merken(speicher, semantik, anweisung, modul);
        return;
    }

    Syn_Deklaration* deklaration = SynAnw_Dekl(anweisung).deklaration;
    Syn_Ausdruck* name_knoten = bis_feld_zgr_element(deklaration->deklaration->namen, 0);
    if (name_knoten == NULL || name_knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        spf_diagnostik_melden_fehler_bezeichner_erwartet(speicher, semantik->diagnostik, deklaration->spanne);
        return;
    }
    BIS_text_t name = SynAusdr_Text(name_knoten).wert;
    SYN_knoten_t* argumente = SynAusdr_Import(SynDekl_Import(deklaration).ausdruck).argumente;
    SPF_modul_t* modul = spf_modul_importieren(
        schöpfer, semantik, SynAusdr_Import(SynDekl_Import(deklaration).ausdruck).dateiname, argumente,
        deklaration->spanne);
    if (modul == NULL || modul->zone == NULL)
    {
        return;
    }
    sem_import_argumente_verweisen(semantik, modul, argumente);
    sem_import_impls_übernehmen(speicher, semantik, modul);

    SEM_symbol_t* symbol = sem_symbol_zone(
        speicher, deklaration->spanne, SYM_MODUL, SYM_BEHANDELT, name, modul->zone);
    symbol->ist_lokal = true;
    symbol->ist_lokal_eingebunden = true;
    deklaration->deklaration->symbol = symbol;
    SEM_symbol_t* vorhanden = spf_sem_zone_symbol_suchen(semantik->zone, name, false);
    if (vorhanden != NULL && sem_ist_selbes_modul(vorhanden, symbol))
    {
        return; // eine andere Datei des Moduls importiert dasselbe unter demselben Namen
    }
    if (!sem_registrieren_symbol(speicher, semantik, semantik->zone, symbol->name, symbol))
    {
        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
            speicher, semantik->diagnostik, deklaration->spanne, name);
    }
}

void
sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    w32 wurzel_gepusht = spf_modul_wurzel_import_beginnen(
        schöpfer,
        semantik->asb != NULL ? semantik->asb->dateiname : bis_text(""));

    g32 anzahl_anweisungen = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_anweisungen; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        Syn_Deklaration* deklaration = anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
            ? SynAnw_Dekl(anweisung).deklaration : NULL;
        if ((anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT
                || (deklaration != NULL && deklaration->art == AST_KNOTEN_DEKLARATION_IMPORT))
            && !sem_späten_import_vormerken(schöpfer->pspeicher, semantik, anweisung))
        {
            sem_import_registrieren(schöpfer, semantik, anweisung);
        }
    }

    if (wurzel_gepusht)
    {
        spf_modul_wurzel_import_beenden(schöpfer);
    }
}

void
sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 anweisung_idx = 0; anweisung_idx < anzahl_elemente; ++anweisung_idx)
    {
        Syn_Anweisung* knoten = bis_feld_zgr_element(semantik->asb->anweisungen, anweisung_idx);
        if (knoten->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG)
        {
            sem_globale_bindung_registrieren(speicher, semantik, knoten);
            continue;
        }
        if (knoten->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_anweisung_t* anweisung = knoten->anweisung;
        Syn_Deklaration* dekl_knoten = anweisung->deklaration.deklaration;
        if (dekl_knoten == NULL)
        {
            continue;
        }
        SYN_deklaration_t* deklaration = dekl_knoten->deklaration;

        // impl-Bloecke haben keine Namen in deklaration->namen
        if (dekl_knoten->art == AST_KNOTEN_DEKLARATION_IMPL)
        {
            SEM_impl_eintrag_t* imp = bis_sf_anfügen(speicher, &semantik->impls);
            memset(imp, 0, sizeof(SEM_impl_eintrag_t));
            imp->deklaration = dekl_knoten;
            imp->ist_generisch_vorlage = (bis_feld_anzahl(deklaration->generik_parameter) > 0);
            if (imp->ist_generisch_vorlage)
            {
                sem_verweise_impl_kopf(semantik, deklaration);
            }
            imp->modul_quelle = spf_stelle_datei(&dekl_knoten->spanne.von).größe > 0
                ? spf_stelle_datei(spf_stelle_ursprung(&dekl_knoten->spanne.von))
                : (semantik->asb != NULL ? semantik->asb->dateiname : bis_text(""));
            imp->modul_zone = semantik->global;
            bis_sf_init(&imp->methoden);
            bis_sf_init(&imp->assoziierte_typen);
            bis_sf_init(&imp->assoziierte_konstanten);
            continue;
        }

        // Konstanten folgen im zweiten Durchgang: ihr Typ kann eine Variante weiter unten sein
        if (dekl_knoten->art == AST_KNOTEN_DEKLARATION_KONSTANTE)
        {
            continue;
        }

        // #umgebung-Erweiterungen sammeln (werden in Pass 2a+ in Umgebung aufgenommen)
        if (dekl_knoten->art == AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD)
        {
            bis_feld_zgr_hinzufügen(speicher, &semantik->umgebung_erweiterungen, dekl_knoten);
            continue;
        }

        // Routinen aus `Name || fremd »…« { … }` landen im Bereich statt im Dateibereich
        SEM_zone_t* ziel_zone = semantik->zone;
        if (dekl_knoten->art == AST_KNOTEN_DEKLARATION_ROUTINE && deklaration->ist_fremd_bereich)
        {
            SEM_symbol_t* bereich = deklaration->fremd_bibliothek_knoten->deklaration->symbol;
            if (bereich == NULL)
            {
                continue; // Der Bereichsname war bereits vergeben und ist gemeldet
            }
            ziel_zone = bereich->zone;
        }

        g32 anzahl_namen = bis_feld_anzahl(deklaration->namen);
        for (g32 namen_idx = 0; namen_idx < anzahl_namen; ++namen_idx)
        {
            Syn_Ausdruck* name_knoten = bis_feld_zgr_element(deklaration->namen, namen_idx);
            BIS_text_t name = SynAusdr_Text(name_knoten).wert;

            switch (dekl_knoten->art)
            {
                case AST_KNOTEN_DEKLARATION_IMPORT:
                {
                    // INFO: bereits in sem_importe_registrieren behandelt
                } break;

                case AST_KNOTEN_DEKLARATION_VARIABLE:
                {
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_VARIABLE, SYM_UNBEHANDELT, name, NULL);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (!Symbol_Gültig(reg))
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    name_knoten->symbol = reg;
                    deklaration->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = reg->datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_ROUTINE:
                {
                    BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
                    SEM_datentyp_t* datentyp = sem_datentyp_routine(speicher, parameter, NULL, dekl_knoten);
                    datentyp->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
                    datentyp->ist_abgeschlossen = false;
                    datentyp->ist_generisch_vorlage = (bis_feld_anzahl(deklaration->generik_parameter) > 0);

                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, name, datentyp);
                    symbol.zone = spf_sem_zone(speicher, name, semantik->global);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, ziel_zone, name, &symbol);
                    if (reg == NULL)
                    {
                        // Gleicher Name wie eine andere Routine: eine Überladung (sss-59j)
                        SEM_symbol_t* kopf = spf_sem_zone_symbol_suchen(ziel_zone, name, false);
                        if (sem_überladung_möglich(kopf, dekl_knoten))
                        {
                            reg = sem_überladung_anhängen(speicher, semantik, kopf, &symbol);
                        }
                    }
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                    // Generische Vorlagen bekommen keine eigene Signatur, nur diese
                    sem_standardwerte_herkunft_merken(dekl_knoten, ziel_zone);
                } break;

                case AST_KNOTEN_DEKLARATION_SCHABLONE:
                case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
                {
                    SEM_datentyp_t* datentyp = dekl_knoten->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG
                        ? sem_datentyp_vereinigung(speicher, dekl_knoten)
                        : sem_datentyp_schablone(speicher, dekl_knoten);
                    datentyp->ist_generisch_vorlage = (bis_feld_anzahl(deklaration->generik_parameter) > 0);
                    datentyp->modul_zone = semantik->zone;
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_VARIANTE:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp_variante(speicher, NULL, dekl_knoten);
                    datentyp->ist_generisch_vorlage = (bis_feld_anzahl(deklaration->generik_parameter) > 0);
                    datentyp->modul_zone = semantik->zone;
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_VERTRAG:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp_vertrag(speicher, dekl_knoten);
                    datentyp->ist_generisch_vorlage = (bis_feld_anzahl(deklaration->generik_parameter) > 0);
                    datentyp->modul_zone = semantik->zone;
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    datentyp->deklaration = dekl_knoten;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_TYP_ALIAS:
                {
                    SEM_datentyp_t* datentyp = sem_datentyp(speicher, SPF_DATENTYP_ART_EINHEIT, 0, false, SPF_DATENTYP_MERKMAL_0);
                    datentyp->deklaration = dekl_knoten;
                    datentyp->ist_generisch_vorlage = (bis_feld_anzahl(deklaration->generik_parameter) > 0);
                    datentyp->modul_zone = semantik->zone;
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }

                    datentyp->symbol = reg;
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                case AST_KNOTEN_DEKLARATION_BIBLIOTHEK:
                case AST_KNOTEN_DEKLARATION_FREMD_TYP:
                {
                    w32 ist_typ = dekl_knoten->art == AST_KNOTEN_DEKLARATION_FREMD_TYP;
                    SEM_datentyp_t* datentyp = NULL;
                    if (ist_typ)
                    {
                        datentyp = sem_datentyp_schablone(speicher, dekl_knoten);
                        datentyp->ist_undurchsichtig = true;
                        datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
                        datentyp->ist_abgeschlossen = true;
                    }
                    SEM_symbol_t symbol = sem_symbol_datentyp(
                        speicher, dekl_knoten->spanne, ist_typ ? SYM_DATENTYP : SYM_BIBLIOTHEK,
                        SYM_BEHANDELT, name, datentyp);
                    symbol.knoten = dekl_knoten;
                    if (deklaration->ist_fremd_bereich)
                    {
                        // Zugriff `Bereich/name` und »mit« laufen wie bei einem Modul
                        symbol.art = SYM_MODUL;
                        symbol.zone = spf_sem_zone(speicher, name, semantik->global);
                    }

                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &symbol);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
                        continue;
                    }
                    if (datentyp != NULL)
                    {
                        datentyp->symbol = reg;
                    }
                    deklaration->symbol = reg;
                    name_knoten->symbol = reg;
                    dekl_knoten->symbol = reg;
                    dekl_knoten->datentyp = datentyp;
                } break;

                default:
                {
                    spf_diagnostik_melden_fehler_unbekannte_deklaration(
                        speicher, semantik->diagnostik, dekl_knoten->spanne, dekl_knoten);
                    continue;
                } break;
            }
        }
    }
}

// `Name || …`: der Wert steht schon fest (spf/bedingt.c). Der Typ einfacher Werte auch; Varianten
// werden bei Bedarf analysiert, weil ihr Typ erst in dieser Semantik entsteht.
static void
sem_konstante_registrieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* dekl_knoten)
{
    SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl_knoten->deklaration->namen, 0);
    SYN_knoten_t* wert = dekl_knoten->deklaration->initialisierung;
    BIS_text_t name = SynAusdr_Text(name_knoten).wert;

    SEM_symbol_t symbol = sem_symbol_datentyp(
        speicher, dekl_knoten->spanne, SYM_KONSTANTE, SYM_UNBEHANDELT, name, NULL);
    symbol.knoten = dekl_knoten;
    symbol.konst_ausdruck = wert;

    if (wert->art == AST_KNOTEN_AUSDRUCK_EINBETTEN)
    {
        // #einbetten wird in sem_konstante_analysieren eingelesen und als []N8 typisiert
    }
    else if (wert->wert == NULL)
    {
        symbol.status = SYM_BEHANDELT; // nicht auswertbar, bereits gemeldet
        symbol.datentyp = semantik->typen.ungültig;
    }
    else if (wert->datentyp->art != SPF_DATENTYP_ART_VARIANTE)
    {
        symbol.status = SYM_BEHANDELT;
        symbol.datentyp = wert->datentyp;
        if (wert->datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL &&
            wert->datentyp->größe <= 8 &&
            wert->wert->art == BIS_WERT_ART_GANZZAHL)
        {
            symbol.hat_konst_wert = true;
            symbol.konst_ganz_wert = wert->wert->wert_g64;
        }
    }

    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, zone, name, &symbol);
    if (reg == NULL)
    {
        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
            speicher, semantik->diagnostik, dekl_knoten->spanne, name);
        return;
    }
    sem_verweise_typ(semantik, dekl_knoten->deklaration->spezifizierung, NULL, 0);
    name_knoten->symbol = reg;
    dekl_knoten->deklaration->symbol = reg;
    dekl_knoten->symbol = reg;
}

static void
sem_konstante_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* knoten)
{
    SYN_knoten_t* wert = knoten->deklaration->initialisierung;
    // Die Auflösung hat den Wert mit dem Typ ihres Teilprogramms versehen: neu bestimmen
    wert->datentyp = NULL;
    SEM_datentyp_t* typ = NULL;
    if (knoten->deklaration->ist_parameter)
    {
        typ = sem_spezifizierung_analysieren(speicher, semantik, knoten->deklaration->spezifizierung);
        if (Datentyp_Gültig(typ) && typ->symbol != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
        }
    }
    sem_ausdruck_analysieren(speicher, semantik, wert, typ);
    symbol->datentyp = Datentyp_Gültig(wert->datentyp) ? wert->datentyp : semantik->typen.ungültig;
    knoten->datentyp = symbol->datentyp;
}

// Eingebaute Typen und Konstanten zum Ziel (k/conditional-compilation.md Abschnitt 6)
void
sem_vorspann_registrieren(SPF_schöpfer_t* schöpfer, SEM_zone_t* system)
{
    if (spf_sem_zone_symbol_suchen(system, bis_text("BETRIEBSSYSTEM"), false) != NULL)
    {
        return;
    }
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_text_t quelle = bis_text("<vorspann>");
    SPF_lexer_t* lexer = spf_lexer(speicher, quelle, bis_text(
        "Betriebssystem || variante { Windows. Linux. Web. }\nArchitektur || variante { X64. }\n"
        "Sicherheitsmodus || variante { Debug. Sicher. Schnell. Klein. }\n"));
    BIS_kette_eintrag_t* empfänger = schöpfer->empfänger.stamm;
    schöpfer->empfänger.stamm = NULL;
    SPF_syntax_t* syntax = spf_syntax(schöpfer, quelle, spf_lexer_starten(schöpfer, lexer, 0));

    SYN_asb_t* asb = speicher->Anfordern(speicher, sizeof(SYN_asb_t));
    *asb = (SYN_asb_t){0};
    asb->dateiname = quelle;
    asb->anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    while (!spf_syn_dateiende(syntax))
    {
        spf_syn_element_einlesen(speicher, syntax, &asb->anweisungen, true);
    }

    SEM_zone_t* global = spf_sem_zone(speicher, quelle, system);
    SEM_t* sem = sem_neu(speicher, asb, system, global);
    sem_deklarationen_registrieren(speicher, sem);
    sem_symbole_analysieren(speicher, sem, false);
    sem_datentypen_abschließen(speicher, sem);
    schöpfer->empfänger.stamm = empfänger;

    // `SELBSTWAHRNEHMUNG`: falsch mit »--ohne-sw« (k/introspection.md)
    const char* literal = schöpfer->ohne_sw ? SCHLÜSSELWORT_UNWAHR : SCHLÜSSELWORT_WAHR;
    SEM_symbol_t* literal_symbol = spf_sem_zone_symbol_suchen(system, bis_text((char*)literal), false);
    SYN_knoten_t* wahrheit = syn_ausdruck_bezeichner(speicher, spf_spanne(), bis_text((char*)literal));
    wahrheit->symbol = literal_symbol;
    wahrheit->datentyp = literal_symbol->datentyp;
    wahrheit->wert = bis_wert_w32(speicher, !schöpfer->ohne_sw);

    BIS_text_t sw = bis_text("SELBSTWAHRNEHMUNG");
    SEM_symbol_t wahrnehmung = sem_symbol_datentyp(
        speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, sw, literal_symbol->datentyp);
    wahrnehmung.konst_ausdruck = wahrheit;
    spf_sem_zone_symbol_registrieren(speicher, system, sw, &wahrnehmung);

    static const char* const namen[][3] = {
        { "Betriebssystem", "BETRIEBSSYSTEM", NULL },
        { "Architektur", "ARCHITEKTUR", NULL },
        { "Sicherheitsmodus", "SICHERHEITSMODUS", NULL },
    };
    static const char* const modi[] = { "Debug", "Sicher", "Schnell", "Klein" }; // wie SPF_sicherheits_modus_e
    const char* werte[] = {
        schöpfer->ziel_web ? "Web" : schöpfer->ziel_sysv ? "Linux" : "Windows", "X64", modi[schöpfer->sicherheits_modus & 3] };
    for (g32 i = 0; i < 3; ++i)
    {
        SEM_symbol_t* typ = spf_sem_zone_symbol_suchen(global, bis_text((char*)namen[i][0]), false);
        spf_sem_zone_symbol_registrieren(speicher, system, typ->name, typ);

        BIS_text_t name = bis_text((char*)namen[i][1]);
        g32 index = sem_datentyp_variante_suchen(typ->datentyp, bis_text((char*)werte[i]));
        SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(typ->datentyp->variante.einträge, index);

        SYN_knoten_t* kurz = syn_ausdruck_variante_kurz(speicher, spf_spanne(), bis_text((char*)werte[i]));
        SYN_knoten_t* wert = syn_ausdruck_ausführen(speicher, spf_spanne(), kurz);
        wert->datentyp = typ->datentyp;
        wert->wert = bis_wert_g64(speicher, eintrag->tag);

        SEM_symbol_t symbol = sem_symbol_datentyp(
            speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, name, typ->datentyp);
        symbol.konst_ausdruck = wert;
        spf_sem_zone_symbol_registrieren(speicher, system, name, &symbol);
    }
}

static void
sem_konstanten_registrieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        Syn_Anweisung* knoten = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (knoten->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
            && knoten->anweisung->deklaration.deklaration != NULL
            && knoten->anweisung->deklaration.deklaration->art == AST_KNOTEN_DEKLARATION_KONSTANTE)
        {
            sem_konstante_registrieren(speicher, semantik, semantik->zone, knoten->anweisung->deklaration.deklaration);
        }
    }
}

void
sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, w32 mit_hauptmethode)
{
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG && anweisung->anweisung->mehrfach_bindung.ist_global)
        {
            BIS_Feld(SYN_bindung_ziel_t*) ziele = anweisung->anweisung->mehrfach_bindung.ziele;
            for (g32 z = 0; z < bis_feld_anzahl(ziele); ++z)
            {
                SEM_symbol_t* symbol = ((SYN_bindung_ziel_t*)bis_feld_zgr_element(ziele, z))->symbol;
                if (symbol != NULL)
                {
                    sem_symbol_analysieren(speicher, semantik, symbol, symbol->knoten);
                }
            }
            continue;
        }
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        Syn_Deklaration* knoten = anweisung->anweisung->deklaration.deklaration;
        if (knoten == NULL || knoten->deklaration == NULL)
        {
            continue;
        }

        g32 anzahl_namen = bis_feld_anzahl(knoten->deklaration->namen);
        for (g32 n = 0; n < anzahl_namen; ++n)
        {
            Syn_Ausdruck* name_knoten = bis_feld_zgr_element(knoten->deklaration->namen, n);
            SEM_symbol_t* symbol = name_knoten != NULL ? name_knoten->symbol : NULL;
            if (symbol == NULL)
            {
                symbol = knoten->deklaration->symbol;
            }
            if (symbol == NULL)
            {
                continue;
            }

            if (mit_hauptmethode &&
                symbol->art == SYM_ROUTINE &&
                !knoten->deklaration->ist_fremd_bereich &&
                bis_text_ist_gleich(symbol->name, bis_text(SSS_HAUPTMETHODE)))
            {
                semantik->hauptmethode = knoten;
            }

            sem_symbol_analysieren(speicher, semantik, symbol, knoten);
        }
    }
}

void
sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    if (symbol == NULL || knoten == NULL)
    {
        return;
    }

    if (symbol->status == SYM_BEHANDELT)
    {
        return;
    }

    if (symbol->status == SYM_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }

    symbol->status = SYM_IN_BEHANDLUNG;

    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            sem_variable_analysieren(speicher, semantik, symbol, knoten);
        } break;

        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            if (bis_feld_anzahl(knoten->deklaration->generik_parameter) > 0)
            {
                sem_generik_routine_definition_prüfen(speicher, semantik, symbol, knoten);
            }
            else
            {
                sem_routine_analysieren(speicher, semantik, symbol, knoten);
            }
        } break;

        case AST_KNOTEN_DEKLARATION_VARIANTE:
        {
            if (bis_feld_anzahl(knoten->deklaration->generik_parameter) == 0)
            {
                sem_variante_analysieren(speicher, semantik, symbol, knoten);
            }
            else
            {
                sem_verweise_generik_typ(semantik, knoten);
            }
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
        {
            if (bis_feld_anzahl(knoten->deklaration->generik_parameter) == 0)
            {
                sem_schablone_analysieren(speicher, semantik, symbol, knoten, false);
            }
            else
            {
                sem_verweise_generik_typ(semantik, knoten);
            }
        } break;

        case AST_KNOTEN_DEKLARATION_VERTRAG:
        {
            sem_vertrag_analysieren(speicher, semantik, symbol, knoten);
        } break;

        case AST_KNOTEN_DEKLARATION_TYP_ALIAS:
        {
            if (bis_feld_anzahl(knoten->deklaration->generik_parameter) == 0)
            {
                sem_alias_auflösen(speicher, semantik, symbol, knoten->deklaration->typ_alias.ziel);
                knoten->datentyp = symbol->datentyp;
            }
            else
            {
                sem_verweise_generik_typ(semantik, knoten);
            }
        } break;

        case AST_KNOTEN_DEKLARATION_KONSTANTE:
        {
            sem_konstante_analysieren(speicher, semantik, symbol, knoten);
        } break;

        case AST_KNOTEN_DEKLARATION_IMPL:
        case AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD:
        case AST_KNOTEN_DEKLARATION_BIBLIOTHEK:
        case AST_KNOTEN_DEKLARATION_FREMD_TYP:
            break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }

    symbol->status = SYM_BEHANDELT;
    knoten->symbol = symbol;
}

// Von `x =; y |= F().` auf Dateiebene bleiben hier nur die Zuweisungen
static void
sem_globale_bindung_zuweisungen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, BIS_feld_t* anweisungen)
{
    BIS_Feld(SYN_knoten_t*) zuweisungen = knoten->anweisung->mehrfach_bindung.zuweisungen;
    for (g32 i = 0; i < bis_feld_anzahl(zuweisungen); ++i)
    {
        SYN_knoten_t* zuweisung = bis_feld_zgr_element(zuweisungen, i);
        sem_anweisung_analysieren(speicher, semantik, zuweisung, NULL);
        bis_feld_zgr_hinzufügen(speicher, anweisungen, zuweisung);
    }
}

// Alles auf Dateiebene, was keine Deklaration ist, geprüft und in der Reihenfolge der Datei
static BIS_feld_t
sem_globale_anweisungen_sammeln(BIS_speicher_t* speicher, SEM_t* semantik)
{
    BIS_Feld(Syn_Anweisung) anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_Feld(Syn_Anweisung) gelaufene = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    g32 anzahl_elemente = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl_elemente; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_LADE
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT
        ||  anweisung->art == AST_KNOTEN_ANWEISUNG_MIT)
        {
            continue;
        }
        // Eine Anweisung, die schon gelaufen ist (REPL), wird noch geprüft, aber nicht mehr ausgeführt
        w32 gelaufen = spf_schöpfer_schon_gelaufen(semantik->schöpfer, semantik->modul, &anweisung->spanne.von);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG && anweisung->anweisung->mehrfach_bindung.ist_global)
        {
            sem_globale_bindung_zuweisungen(speicher, semantik, anweisung, gelaufen ? &gelaufene : &anweisungen);
            continue;
        }

        sem_anweisung_analysieren(speicher, semantik, anweisung, NULL);
        if (gelaufen)
        {
            continue;
        }
        bis_feld_zgr_hinzufügen(speicher, &anweisungen, anweisung);
    }
    return anweisungen;
}

void
sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    if (semantik == NULL || semantik->hauptmethode == NULL)
    {
        return;
    }
    SYN_knoten_t* hauptmethode = semantik->hauptmethode;
    BIS_Feld(Syn_Anweisung) anweisungen = sem_globale_anweisungen_sammeln(speicher, semantik);

    Syn_Anweisung* rumpf = hauptmethode->deklaration->routine.ausdruck->ausdruck->routine.rumpf;
    bis_feld_zgr_hinzufügen(speicher, &anweisungen, rumpf);

    SYN_knoten_t* block = syn_anweisung_block(speicher, spf_spanne_bereich(rumpf->spanne, rumpf->spanne), anweisungen);
    hauptmethode->deklaration->routine.ausdruck->ausdruck->routine.rumpf = block;
    semantik->hauptblock = block;
    semantik->hauptrumpf = rumpf;
}

void
sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    BIS_Feld(Syn_Anweisung) anweisungen = sem_globale_anweisungen_sammeln(speicher, semantik);
    if (bis_feld_anzahl(anweisungen) > 0)
    {
        SYN_knoten_t* erste = bis_feld_zgr_element(anweisungen, 0);
        semantik->globale_anweisungen = syn_anweisung_block(speicher, erste->spanne, anweisungen);
    }
}

// Steht seit `vorher` eine Meldung über einen Kreis da? Dann ist ein fehlender Datentyp nur deren Folge.
static w32
sem_kreis_gemeldet(const SEM_t* semantik, g32 vorher)
{
    for (g32 i = vorher; i < bis_feld_anzahl(semantik->diagnostik->meldungen); ++i)
    {
        const SPF_meldung_t* meldung = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        if (meldung->fehler != NULL && meldung->fehler->kennung == SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT)
        {
            return true;
        }
    }
    return false;
}

// Nimmt das laufende `&` nur den Ort von `name`, ohne den Wert zu lesen (`&k`, `&k/feld`, `&f[0]`)?
static w32
sem_nur_adresse(const SEM_t* semantik, const SYN_knoten_t* name, const SEM_datentyp_t* datentyp)
{
    const SYN_knoten_t* k = semantik->adresse_operand;
    w32 direkt = true;
    while (k != NULL && k != name)
    {
        switch (k->art)
        {
            case AST_KNOTEN_AUSDRUCK_KLAMMER: k = k->ausdruck->klammer.ausdruck; break;
            case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT: k = k->ausdruck->eigenschaft.basis; direkt = false; break;
            case AST_KNOTEN_AUSDRUCK_INDEX: k = k->ausdruck->index.basis; direkt = false; break;
            default: return false;
        }
    }
    // Durch einen Zeiger hindurch wäre es doch ein Lesen
    return k == name && k != NULL && (direkt || datentyp->art != SPF_DATENTYP_ART_ZEIGER);
}

// `C || #bibliothek »…«.` nennt nur die Bibliothek: `C` ist kein Wert, und in `C/` steht nichts (k/ffi.md 2)
static w32
sem_bibliothek_als_wert_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const SEM_symbol_t* symbol)
{
    if (symbol->art != SYM_BIBLIOTHEK)
    {
        return false;
    }
    int n = (int)symbol->name.größe;
    const char* name = symbol->name.daten;
    spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, spanne,
        spf_diagnostik_formatieren(speicher,
            "»%.*s« benennt nur die Bibliothek. Die Routinen aus »fremd %.*s { … }« ruft man ohne »%.*s/«; "
            "mit Vorsilbe geht es über »%.*s || fremd »…« { … }«.",
            n, name, n, name, n, name, n, name));
    return true;
}

// `x |= F(x).` auf Dateiebene, auch über andere Variablen: `x` hat noch keinen Wert. In einem Rumpf
// (Lambda, Ausprägung) ist nur der fehlende Datentyp ein Problem, denn er läuft später.
static w32
sem_globale_in_arbeit_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* knoten, const SEM_symbol_t* symbol)
{
    if (symbol->art != SYM_VARIABLE || symbol->status != SYM_IN_BEHANDLUNG)
    {
        return false;
    }
    w32 hat_typ = Datentyp_Gültig(symbol->datentyp);
    if (hat_typ && (semantik->zone != semantik->global || sem_nur_adresse(semantik, knoten, symbol->datentyp)))
    {
        return false;
    }
    if (hat_typ || (semantik->zone == semantik->global && semantik->adresse_operand == NULL))
    {
        spf_diagnostik_melden_fehler_kreis(speicher, semantik->diagnostik, knoten->spanne,
            spf_diagnostik_formatieren(speicher,
                "»%.*s« hat hier noch keinen Wert: Der eigene Anfangswert liest die Variable, direkt oder über andere.",
                (int)symbol->name.größe, symbol->name.daten));
    }
    else
    {
        spf_diagnostik_melden_fehler_kreis(speicher, semantik->diagnostik, knoten->spanne,
            spf_diagnostik_formatieren(speicher,
                "Der Datentyp von »%.*s« steht hier noch nicht fest, weil er sich erst aus diesem Anfangswert ergibt; "
                "ihn hinschreiben: %.*s | Typ = ….",
                (int)symbol->name.größe, symbol->name.daten, (int)symbol->name.größe, symbol->name.daten));
    }
    return true;
}

void
sem_variable_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    if (SynDekl(knoten)->bindung != NULL)
    {
        sem_globale_bindung_analysieren(speicher, semantik, SynDekl(knoten)->bindung);
        return;
    }

    SEM_datentyp_t* datentyp = NULL;

    if (Spezifizierung_Gültig(SynDekl(knoten)->spezifizierung))
    {
        datentyp = sem_spezifizierung_analysieren(speicher, semantik, SynDekl(knoten)->spezifizierung);
        if (datentyp != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, datentyp->symbol, datentyp, false);
        }
        // Der Anfangswert darf die eigene Adresse nehmen: `k | Knoten = { /nächster = &k }`
        symbol->datentyp = datentyp;
    }

    g32 meldungen_vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);
    Syn_Ausdruck* init = SynDekl(knoten)->initialisierung;
    if (Ausdruck_Gültig(init))
    {
        sem_ausdruck_analysieren(speicher, semantik, init, datentyp);
        sem_closure_global_prüfen(speicher, semantik, init);
        if (!Datentyp_Gültig(datentyp))
        {
            datentyp = sem_typ_konkretisieren(semantik, init->datentyp);
        }
        else if (Datentyp_Gültig(init->datentyp))
        {
            if (datentyp->art == SPF_DATENTYP_ART_ZEIGER &&
                datentyp->zeiger.basis != NULL &&
                datentyp->zeiger.basis->art != SPF_DATENTYP_ART_EINHEIT &&
                init->symbol == semantik->typen.symbol_nichts)
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, init->spanne,
                    bis_text("nichts darf keinem Non-Null-Zeiger zugewiesen werden; verwende Option[*T]."));
            }
            else if (!sem_wert_passt(speicher, semantik, datentyp, init))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, init->spanne, datentyp, init->datentyp);
            }
        }
    }

    if (!Datentyp_Gültig(datentyp))
    {
        if (!sem_kreis_gemeldet(semantik, meldungen_vorher))
        {
            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, knoten->spanne);
        }
        datentyp = semantik->typen.ungültig;
    }

    // Eine globale Variable ohne Wert beginnt genullt; das muss ein gültiger Wert sein
    if (!Ausdruck_Gültig(init) && Datentyp_Gültig(datentyp) && !sem_datentyp_nullbar(datentyp, true))
    {
        sem_fehler_wert_fehlt(speicher, semantik, knoten->spanne, "Der Wert der globalen Variable", symbol->name);
    }

    symbol->datentyp = datentyp;
    knoten->symbol = symbol;
    knoten->datentyp = datentyp;
}

// INFO: jeder sprung muss auf ein <name>. derselben Routine zeigen
static void
sem_sprungmarken_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 sprung_anzahl = bis_feld_anzahl(semantik->marken_sprünge);
    g32 marken_anzahl = bis_feld_anzahl(semantik->marken_deklariert);
    for (g32 i = 0; i < sprung_anzahl; ++i)
    {
        SYN_knoten_t* sprung = *(SYN_knoten_t**)bis_feld_zgr_element(semantik->marken_sprünge, i);
        SYN_knoten_t* ziel = sprung->anweisung->sprung.markierung;
        if (ziel == NULL || ziel->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            continue;
        }
        BIS_text_t name = SynAusdr_Text(ziel).wert;
        w32 gefunden = false;
        for (g32 j = 0; j < marken_anzahl && !gefunden; ++j)
        {
            SYN_knoten_t* marke = *(SYN_knoten_t**)bis_feld_zgr_element(semantik->marken_deklariert, j);
            gefunden = bis_text_ist_gleich(marke->anweisung->markierung.markierung, name);
            if (gefunden)
            {
                sem_verweis_auf(semantik, name, ziel->spanne, marke->spanne, SPF_NAME_MARKE, NULL);
            }
        }
        if (!gefunden)
        {
            spf_diagnostik_melden_fehler_unbekannte_marke(speicher, semantik->diagnostik, ziel->spanne, name);
        }
    }
}

static void sem_routine_rumpf_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, Syn_Deklaration* knoten);

// Mit Abonnenten (Werkbank): je Routine ein Ereignis mit der Zeit ohne darin geprüfte andere Routinen
void
sem_routine_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    SPF_schöpfer_t* schöpfer = semantik->schöpfer;
    if (!spf_schöpfer_hat_empfänger(schöpfer) || symbol == NULL)
    {
        sem_routine_rumpf_analysieren(speicher, semantik, symbol, knoten);
        return;
    }
    n64 innen_vorher = schöpfer->routine_innen_ns;
    schöpfer->routine_innen_ns = 0;
    n64 anfang = spf_schöpfer_zeit_ns(schöpfer);
    sem_routine_rumpf_analysieren(speicher, semantik, symbol, knoten);
    n64 gesamt = spf_schöpfer_zeit_ns(schöpfer) - anfang;
    n64 eigene = gesamt > schöpfer->routine_innen_ns ? gesamt - schöpfer->routine_innen_ns : 0;
    schöpfer->routine_innen_ns = innen_vorher + gesamt;

    if (schöpfer->stamm_asb != NULL && knoten != NULL)
    {
        if (schöpfer->geprüfte_routinen == NULL)
        {
            schöpfer->geprüfte_routinen = bis_tabelle_erstellen(schöpfer->pspeicher);
            bis_tabelle_init(schöpfer->pspeicher, schöpfer->geprüfte_routinen, 128);
        }
        char puffer[512];
        int n = snprintf(puffer, sizeof(puffer), "%.*s@%lld:%.*s",
            (int)spf_stelle_datei(&knoten->spanne.von).größe,
            spf_stelle_datei(&knoten->spanne.von).daten != NULL ? spf_stelle_datei(&knoten->spanne.von).daten : "",
            (long long)knoten->spanne.von.versatz,
            (int)symbol->name.größe,
            symbol->name.daten != NULL ? symbol->name.daten : "");
        if (n > 0)
        {
            if (n >= (int)sizeof(puffer))
            {
                n = (int)sizeof(puffer) - 1;
            }
            BIS_text_t schlüssel = { .daten = puffer, .größe = n, .länge = n };
            if (bis_tabelle_suchen(schöpfer->geprüfte_routinen, schlüssel) != NULL)
            {
                return;
            }
            char* kopie = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, (g64)n + 1);
            memcpy(kopie, puffer, (size_t)n);
            kopie[n] = '\0';
            bis_tabelle_setzen(schöpfer->pspeicher, schöpfer->geprüfte_routinen, bis_text(kopie), (void*)1);
        }
    }

    SPF_ereignis_t ereignis = {
        .art = SPF_EREIGNIS_ART_ROUTINE_GEPRÜFT,
        .quelle = knoten != NULL ? spf_stelle_datei(&knoten->spanne.von) : bis_text(""),
        .routine = { .name = symbol->name, .dauer_ns = eigene },
    };
    if (knoten != NULL && spf_stelle_text(&knoten->spanne.von).daten != NULL && spf_stelle_text(&knoten->spanne.von).größe > 0)
    {
        ereignis.routine.zeile =
            spf_quelle_position_aus_text(spf_stelle_text(&knoten->spanne.von), knoten->spanne.von.versatz).zeile;
    }
    spf_schöpfer_ereignis_melden(schöpfer, &ereignis);
}

// So viele Ergebnisse trägt ein Aufruf in der VM und nativ. Ein Bündel zu 32 Byte reist in zwei Hälften
#define SEM_ERGEBNISSE_HÖCHSTENS 16

static void
sem_ergebnisse_zählen(BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_t* routine_typ, SPF_spanne_t spanne)
{
    g32 plätze = 0;
    w32 breite = false;
    for (g32 i = 0; i < bis_feld_anzahl(routine_typ->routine.rückgaben); ++i)
    {
        const SEM_datentyp_t* dt = sem_datentyp_voll(*(SEM_datentyp_t**)bis_feld_zgr_element(routine_typ->routine.rückgaben, i));
        w32 breit = dt != NULL && dt->art == SPF_DATENTYP_ART_BÜNDEL && dt->größe == 32;
        plätze += breit ? 2 : 1;
        breite = breite || breit;
    }
    if (plätze > SEM_ERGEBNISSE_HÖCHSTENS)
    {
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, breite
            ? bis_text("Eine Routine liefert höchstens 16 Ergebnisse, und ein Bündel zu 32 Byte zählt doppelt: lieber eine Schablone zurückgeben.")
            : bis_text("Eine Routine liefert höchstens 16 Ergebnisse: lieber eine Schablone zurückgeben."));
    }
}

static void
sem_routine_rumpf_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten)
{
    semantik->zu_tief_gemeldet = false;
    sem_routine_signatur_vorbereiten(speicher, semantik, symbol, knoten);

    SEM_datentyp_t* datentyp = symbol->datentyp;
    Syn_Ausdruck* routine = SynDekl(knoten)->routine.ausdruck;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return;
    }

    SEM_zone_t* z = symbol->zone;
    if (z == NULL)
    {
        z = spf_sem_zone(speicher, symbol->name, semantik->zone);
        symbol->zone = z;
    }
    SEM_zone_t* vorher_zone = semantik->zone;
    z->über = routine->ausdruck->routine.heimat_zone != NULL
        ? routine->ausdruck->routine.heimat_zone
        : semantik->zone;
    z->ist_routine = true;

    sem_zone_betreten(speicher, semantik, z);
    {
        if (Anweisung_Gültig(routine->ausdruck->routine.rumpf))
        {
            SEM_datentyp_t* rückgabe = datentyp->routine.rückgabe != NULL
                ? datentyp->routine.rückgabe
                : semantik->typen.einheit;

            SEM_datentyp_t* vorher_rückgabe = semantik->aktuelle_routine_rückgabe;
            SEM_datentyp_t* vorher_routine = semantik->aktuelle_routine_typ;
            semantik->aktuelle_routine_rückgabe = rückgabe;
            semantik->aktuelle_routine_typ = datentyp;
            sem_ergebnisse_zählen(speicher, semantik, datentyp, Spezifizierung_Gültig(routine->ausdruck->routine.rückgabe)
                ? routine->ausdruck->routine.rückgabe->spanne : knoten->spanne);
            BIS_Feld(SYN_knoten_t*) vorher_deklariert = semantik->marken_deklariert;
            BIS_Feld(SYN_knoten_t*) vorher_sprünge = semantik->marken_sprünge;
            w32 vorher_aktiv = semantik->marken_aktiv;
            semantik->marken_aktiv = true;
            // Entsteht der Rumpf mitten in einem anderen (Ausprägung, Lambda), gelten dessen Schleifen und
            // `weiche`-Ausdrücke hier nicht
            BIS_stapel_t vorher_schleifen = semantik->markierungen;
            SEM_weiche_kontext_t* vorher_weiche = semantik->weiche_kontext;
            if (vorher_schleifen.anzahl_elemente > 0)
            {
                semantik->markierungen = bis_stapel(speicher, sizeof(BIS_paar_text_t));
            }
            semantik->weiche_kontext = NULL;
            semantik->marken_deklariert = bis_feld_zgr(speicher, sizeof(SYN_knoten_t*));
            semantik->marken_sprünge = bis_feld_zgr(speicher, sizeof(SYN_knoten_t*));
            w32 erg = sem_anweisung_analysieren(
                speicher, semantik, routine->ausdruck->routine.rumpf, rückgabe);
            sem_sprungmarken_prüfen(speicher, semantik);
            sem_zuweisung_prüfen(speicher, semantik, routine->ausdruck->routine.rumpf,
                bis_feld_anzahl(semantik->marken_deklariert) > 0 || bis_feld_anzahl(semantik->marken_sprünge) > 0);
            semantik->markierungen = vorher_schleifen;
            semantik->weiche_kontext = vorher_weiche;
            semantik->marken_deklariert = vorher_deklariert;
            semantik->marken_sprünge = vorher_sprünge;
            semantik->marken_aktiv = vorher_aktiv;
            semantik->aktuelle_routine_rückgabe = vorher_rückgabe;
            semantik->aktuelle_routine_typ = vorher_routine;

            // Haben alle Rückgaben einen Standardwert, darf der Rumpf ohne `ergo` enden
            if (!erg && Datentyp_Gültig(rückgabe) && rückgabe->art != SPF_DATENTYP_ART_EINHEIT &&
                !sem_rückgabe_alle_standards(datentyp))
            {
                SPF_spanne_t spanne = Spezifizierung_Gültig(routine->ausdruck->routine.rückgabe)
                    ? routine->ausdruck->routine.rückgabe->spanne
                    : knoten->spanne;
                spf_diagnostik_melden_fehler_rückgabe_fehlt(speicher, semantik->diagnostik, spanne);
            }
        }
    }
    sem_zone_verlassen(semantik);
    semantik->zone = vorher_zone; // über einer geprägten Routine liegt nicht der Bereich, aus dem wir kommen
}

static w32
sem_konstante_ganzzahl_auswerten(SYN_knoten_t* knoten, g64* erg)
{
    if (knoten == NULL || knoten->ausdruck == NULL)
    {
        return false;
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            if (knoten->ausdruck->ganzzahl.hoch != 0) return false; // Konstanten rechnen in 64 Bit
            if (erg != NULL) *erg = knoten->ausdruck->ganzzahl.normiert;
            return true;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT: // `Typ/MAX`, `Modul/N`
            if (knoten->symbol != NULL && knoten->symbol->hat_konst_wert)
            {
                if (erg != NULL) *erg = knoten->symbol->konst_ganz_wert;
                return true;
            }
            return false;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            g64 v = 0;
            if (!sem_konstante_ganzzahl_auswerten(knoten->ausdruck->unär.ausdruck, &v))
            {
                return false;
            }
            if (knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_MINUS)
            {
                if (erg != NULL) *erg = -v;
                return true;
            }
            return false;
        }

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return sem_konstante_ganzzahl_auswerten(knoten->ausdruck->klammer.ausdruck, erg);

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            g64 l = 0, r = 0;
            if (!sem_konstante_ganzzahl_auswerten(knoten->ausdruck->binär.links, &l) ||
                !sem_konstante_ganzzahl_auswerten(knoten->ausdruck->binär.rechts, &r))
            {
                return false;
            }
            switch (knoten->ausdruck->binär.op)
            {
                case AST_AUSDRUCK_BINÄR_ADDITION:       if (erg) *erg = l + r; return true;
                case AST_AUSDRUCK_BINÄR_SUBTRAKTION:    if (erg) *erg = l - r; return true;
                case AST_AUSDRUCK_BINÄR_MULTIPLIKATION: if (erg) *erg = l * r; return true;
                case AST_AUSDRUCK_BINÄR_DIVISION:
                case AST_AUSDRUCK_BINÄR_MODULO:
                    if (r == 0 || (r == -1 && l == INT64_MIN)) return false;
                    if (erg) *erg = knoten->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_DIVISION ? l / r : l % r;
                    return true;
                case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS:
                    if (l < 0 || r < 0 || r > 62 || l > (INT64_MAX >> r)) return false;
                    if (erg) *erg = l << r;
                    return true;
                case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS:
                    if (l < 0 || r < 0 || r > 63) return false;
                    if (erg) *erg = l >> r;
                    return true;
                default: return false;
            }
        }

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            if (knoten->ausdruck->aufruf.rechenschritt != NULL)
            {
                return sem_konstante_ganzzahl_auswerten(knoten->ausdruck->aufruf.rechenschritt, erg);
            }
            SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
            if (basis == NULL || basis->symbol == NULL || basis->symbol->art != SYM_DATENTYP ||
                !Datentyp_Gültig(basis->datentyp) ||
                basis->datentyp->art != SPF_DATENTYP_ART_GANZE_ZAHL ||
                basis->datentyp->größe > 8 ||
                bis_feld_anzahl(knoten->ausdruck->aufruf.argumente) != 1)
            {
                return false;
            }
            SYN_knoten_t* arg = bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, 0);
            while (arg != NULL && arg->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
            {
                arg = arg->ausdruck->klammer.ausdruck;
            }
            g64 v = 0;
            w32 ok = sem_konstante_ganzzahl_auswerten(arg, &v);
            if (!ok && arg != NULL && Datentyp_Gültig(arg->datentyp) &&
                arg->datentyp->art == SPF_DATENTYP_ART_VARIANTE && !arg->datentyp->variante.hat_payload)
            {
                SYN_knoten_t* quelle = arg;
                if (quelle->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                    quelle->symbol != NULL && quelle->symbol->konst_ausdruck != NULL)
                {
                    quelle = quelle->symbol->konst_ausdruck;
                }
                if (quelle->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
                    quelle->ausdruck->eigenschaft.eigenschaft != NULL)
                {
                    BIS_text_t ename = SynAusdr_Text(quelle->ausdruck->eigenschaft.eigenschaft).wert;
                    g32 vidx = sem_datentyp_variante_suchen(arg->datentyp, ename);
                    if (vidx >= 0)
                    {
                        SEM_datentyp_variante_eintrag_t* ve =
                            bis_feld_zgr_element(arg->datentyp->variante.einträge, vidx);
                        if (ve != NULL)
                        {
                            v = ve->tag;
                            ok = true;
                        }
                    }
                }
                else if (quelle->wert != NULL && quelle->wert->art == BIS_WERT_ART_GANZZAHL)
                {
                    v = quelle->wert->wert_g64;
                    ok = true;
                }
            }
            if (!ok)
            {
                return false;
            }
            w32 vorzeichenlos = (basis->datentyp->merkmale & SPF_DATENTYP_MERKMAL_VORZEICHENLOS) != 0;
            if (basis->datentyp->größe == 1)      v = vorzeichenlos ? (g64)(n8)v  : (g64)(g8)v;
            else if (basis->datentyp->größe == 2) v = vorzeichenlos ? (g64)(n16)v : (g64)(g16)v;
            else if (basis->datentyp->größe == 4) v = vorzeichenlos ? (g64)(n32)v : (g64)(g32)v;
            if (erg != NULL) *erg = v;
            return true;
        }

        default:
            return false;
    }
}

// Zwei Einträge ohne festen Tag-Typ, einer leer, einer mit einem Zeiger (nicht '*dyn') oder Routinenwert
static w32
sem_variante_nische_anwenden(SEM_datentyp_t* datentyp, SYN_knoten_t* var_ausdruck)
{
    if (Spezifizierung_Gültig(var_ausdruck->ausdruck->variante.tag_typ) ||
        bis_feld_anzahl(datentyp->variante.einträge) != 2)
    {
        return false;
    }

    SEM_datentyp_variante_eintrag_t* leer = NULL;
    SEM_datentyp_variante_eintrag_t* voll = NULL;
    for (g32 i = 0; i < 2; ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(datentyp->variante.einträge, i);
        if (e->art == SYN_VARIANTE_EINTRAG_EINHEIT)
        {
            leer = e;
        }
        else if (e->art == SYN_VARIANTE_EINTRAG_EINZEL && e->einzel_typ != NULL &&
                 (e->einzel_typ->art == SPF_DATENTYP_ART_ROUTINE ||
                  (e->einzel_typ->art == SPF_DATENTYP_ART_ZEIGER && !sem_datentyp_ist_dyn_zeiger(e->einzel_typ))))
        {
            voll = e;
        }
    }
    if (leer == NULL || voll == NULL)
    {
        return false;
    }

    datentyp->variante.ist_nische = true;
    datentyp->variante.nische_typ = voll->einzel_typ;
    datentyp->variante.nische_leer_tag = leer->tag;
    datentyp->variante.nische_voll_tag = voll->tag;
    return true;
}

static void
sem_layout_aufschieben(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp)
{
    bis_feld_zgr_hinzufügen(speicher, &semantik->aufgeschoben, &datentyp);
}

// Nach dem äußersten Layout sind die zurückgestellten Zeigerziele an der Reihe
static void
sem_layout_beenden(BIS_speicher_t* speicher, SEM_t* semantik)
{
    if (--semantik->layout_tiefe > 0)
    {
        return;
    }
    if (semantik->layout_kette >= SEM_MAX_LAYOUT_KETTE)
    {
        return; // eine äußere Schleife arbeitet die Liste weiter ab
    }
    semantik->layout_kette += 1;
    while (semantik->aufgeschoben_erledigt < bis_feld_anzahl(semantik->aufgeschoben))
    {
        SEM_datentyp_t* dt = *(SEM_datentyp_t**)bis_feld_zgr_element(
            semantik->aufgeschoben, semantik->aufgeschoben_erledigt++);
        if (dt->art == SPF_DATENTYP_ART_FELD)
        {
            sem_datentyp_abschließen(speicher, semantik, NULL, dt, false);
        }
        else if (dt->generik_vorlage != NULL)
        {
            sem_instanz_fertigstellen(speicher, semantik, dt);
        }
        else if (dt->status != SPF_DATENTYP_STATUS_BEHANDELT && dt->symbol != NULL && dt->symbol->knoten != NULL)
        {
            SEM_zone_t* gesicherte_zone = semantik->zone;
            semantik->zone = semantik->global;
            sem_symbol_analysieren(speicher, semantik, dt->symbol, dt->symbol->knoten);
            semantik->zone = gesicherte_zone;
        }
    }
    semantik->layout_kette -= 1;
}

// Wer einen Alias nennt, während dessen Ziel bestimmt wird, steht in einem Kreis aus Aliasen
static w32
sem_alias_ist_offen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SPF_spanne_t spanne)
{
    if (symbol->status != SYM_IN_BEHANDLUNG || symbol->knoten == NULL ||
        symbol->knoten->art != AST_KNOTEN_DEKLARATION_TYP_ALIAS ||
        bis_feld_anzahl(symbol->knoten->deklaration->generik_parameter) > 0)
    {
        return false;
    }
    spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, spanne);
    return true;
}

// Ein Alias benennt sein Ziel nur: das Layout wartet wie hinter '*', sonst träfe ein `*Alias` im
// Ziel auf den noch offenen Alias (sss-6e3). Er muss vor den zurückgestellten Layouts feststehen.
static void
sem_alias_auflösen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* ziel)
{
    semantik->layout_tiefe++;
    semantik->hinter_zeiger = true;
    SEM_datentyp_t* zdt = sem_spezifizierung_analysieren(speicher, semantik, ziel);
    symbol->datentyp = Datentyp_Gültig(zdt) ? zdt : semantik->typen.ungültig;
    symbol->status = SYM_BEHANDELT;
    sem_layout_beenden(speicher, semantik);
}

// Ein festes Feld als Typargument kann noch ohne Größe sein (es stand hinter einem Zeiger). Vor dem
// Layout der Ausprägung wird es vermessen, außer sein Element entsteht gerade: dann zeigt sie nur darauf.
static void
sem_typargumente_vermessen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* ausprägung)
{
    for (g32 i = 0; i < bis_feld_anzahl(ausprägung->generik_typ_args); ++i)
    {
        SEM_datentyp_t* arg = *(SEM_datentyp_t**)bis_feld_zgr_element(ausprägung->generik_typ_args, i);
        if (arg == NULL || arg->art != SPF_DATENTYP_ART_FELD || arg->ist_abgeschlossen)
        {
            continue;
        }
        SEM_datentyp_t* element = arg;
        while (element != NULL && element->art == SPF_DATENTYP_ART_FELD && element->feld.anzahl >= 0)
        {
            element = element->feld.basis;
        }
        if (element != NULL && element->status != SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
        {
            sem_datentyp_abschließen(speicher, semantik, NULL, arg, false);
        }
    }
}

void
sem_variante_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* deklaration)
{
    if (symbol == NULL || deklaration == NULL)
    {
        return;
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (datentyp == NULL || datentyp->ist_abgeschlossen)
    {
        return;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, deklaration->spanne);
        return;
    }
    datentyp->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;

    if (symbol->zone == NULL)
    {
        symbol->zone = spf_sem_zone(speicher, symbol->name, semantik->zone);
    }
    symbol->zone->über = semantik->zone;
    symbol->zone->nur_mitglieder = true;

    SYN_knoten_t* var_ausdruck = deklaration->deklaration->variante.ausdruck;
    if (var_ausdruck == NULL || var_ausdruck->art != AST_KNOTEN_AUSDRUCK_VARIANTE || var_ausdruck->ausdruck == NULL)
    {
        datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
        datentyp->ist_abgeschlossen = true;
        return;
    }

    semantik->layout_tiefe++;
    SEM_zone_t* aufrufer_zone = semantik->zone;
    if (datentyp->bindungs_zone != NULL)
    {
        semantik->zone = datentyp->bindungs_zone;
        symbol->zone->über = semantik->zone;
        sem_typargumente_vermessen(speicher, semantik, datentyp);
    }

    // Optionaler expliziter Tag-Typ: variante(n8) { ... }
    SEM_datentyp_t* tag_typ = semantik->typen.g32;
    if (Spezifizierung_Gültig(var_ausdruck->ausdruck->variante.tag_typ))
    {
        SEM_datentyp_t* gewünscht = sem_spezifizierung_analysieren(
            speicher, semantik, var_ausdruck->ausdruck->variante.tag_typ);
        if (Datentyp_Gültig(gewünscht) && sem_datentyp_ist_ganzzahl(gewünscht))
        {
            tag_typ = gewünscht;
        }
        else
        {
            spf_diagnostik_melden_fehler_variante(
                speicher, semantik->diagnostik, var_ausdruck->ausdruck->variante.tag_typ->spanne,
                bis_text("Tag-Typ einer variante muss ein Ganzzahltyp sein (z. B. N8, G32)."));
        }
    }
    datentyp->variante.tag_typ = tag_typ;

    g64 tag_größe = (tag_typ != NULL && tag_typ->größe > 0) ? tag_typ->größe : 4;
    g64 tag_ausr  = (tag_typ != NULL && tag_typ->ausrichtung > 0) ? tag_typ->ausrichtung : tag_größe;

    g64 max_payload = 0;
    g64 max_payload_ausr = 1;
    w32 hat_payload = false;
    g64 nächster_tag = 0;

    sem_zone_betreten(speicher, semantik, symbol->zone);
    {
        BIS_feld_t einträge = var_ausdruck->ausdruck->variante.einträge;
        g32 anzahl = bis_feld_anzahl(einträge);
        for (g32 i = 0; i < anzahl; ++i)
        {
            SYN_variante_eintrag_t* syn_e = bis_feld_zgr_element(einträge, i);
            if (syn_e == NULL)
            {
                continue;
            }

            if (syn_e->hat_ungültige_init)
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, syn_e->spanne,
                    bis_text("Payload-Standardwerte sind in variante nicht erlaubt; '=' ist ausschließlich für Ganzzahl-Diskriminanten reserviert."));
            }

            g64 tag_wert = nächster_tag;
            if (syn_e->diskriminante != NULL && Ausdruck_Gültig(syn_e->diskriminante))
            {
                sem_ausdruck_analysieren(speicher, semantik, syn_e->diskriminante, tag_typ);
                if (!sem_konstante_ganzzahl_auswerten(syn_e->diskriminante, &tag_wert)
                    && Datentyp_Gültig(syn_e->diskriminante->datentyp)) // sonst ist es schon gemeldet
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, syn_e->diskriminante->spanne,
                        bis_text("Diskriminante einer variante muss eine konstante Ganzzahl sein."));
                }
            }
            nächster_tag = tag_wert + 1;

            // Pruefen auf doppelte Diskriminante
            g32 bisher_anz = bis_feld_anzahl(datentyp->variante.einträge);
            for (g32 k = 0; k < bisher_anz; ++k)
            {
                SEM_datentyp_variante_eintrag_t* alt = bis_feld_zgr_element(datentyp->variante.einträge, k);
                if (alt != NULL && alt->tag == tag_wert)
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, syn_e->spanne,
                        bis_text("Doppelter Diskriminantenwert in variante."));
                    break;
                }
            }

            SEM_datentyp_variante_eintrag_t* sem_e = sem_datentyp_variante_eintrag(
                speicher, syn_e->name, syn_e->art, tag_wert);
            sem_e->marken = syn_e->marken;

            switch (syn_e->art)
            {
                case SYN_VARIANTE_EINTRAG_BEDINGT: break; // vorher flachgelegt
                case SYN_VARIANTE_EINTRAG_EINHEIT:
                {
                    sem_e->einzel_typ = semantik->typen.einheit;
                    sem_e->payload_größe = 0;
                    sem_e->payload_ausrichtung = 1;
                } break;

                case SYN_VARIANTE_EINTRAG_EINZEL:
                {
                    SEM_datentyp_t* pdt = sem_spezifizierung_analysieren(speicher, semantik, syn_e->einzel_typ);
                    if (Datentyp_Gültig(pdt))
                    {
                        sem_datentyp_abschließen(speicher, semantik, pdt->symbol, pdt, false);
                        sem_e->einzel_typ = pdt;
                        sem_e->payload_größe = pdt->größe;
                        sem_e->payload_ausrichtung = pdt->ausrichtung > 0 ? pdt->ausrichtung : 1;
                        if (pdt->art != SPF_DATENTYP_ART_EINHEIT)
                        {
                            hat_payload = true;
                        }
                    }
                    else
                    {
                        sem_e->einzel_typ = semantik->typen.ungültig;
                    }
                } break;

                case SYN_VARIANTE_EINTRAG_TUPEL:
                {
                    g32 t_anz = bis_feld_anzahl(syn_e->tupel_typen);
                    g64 versatz = 0;
                    g64 t_ausr = 1;
                    for (g32 t = 0; t < t_anz; ++t)
                    {
                        SYN_knoten_t* t_spez = bis_feld_zgr_element(syn_e->tupel_typen, t);
                        SEM_datentyp_t* t_dt = sem_spezifizierung_analysieren(speicher, semantik, t_spez);
                        if (Datentyp_Gültig(t_dt))
                        {
                            sem_datentyp_abschließen(speicher, semantik, t_dt->symbol, t_dt, false);
                        }
                        else
                        {
                            t_dt = semantik->typen.ungültig;
                        }
                        g64 ea = (t_dt != NULL && t_dt->ausrichtung > 0) ? t_dt->ausrichtung : 1;
                        g64 eg = (t_dt != NULL && t_dt->größe > 0) ? t_dt->größe : 0;
                        versatz = sem_datentyp_ausrichten(versatz, ea);
                        if (ea > t_ausr) t_ausr = ea;
                        bis_feld_zgr_hinzufügen(speicher, &sem_e->tupel_typen, &t_dt);
                        bis_feld_zgr_hinzufügen(speicher, &sem_e->tupel_versätze, &versatz);
                        versatz += eg;
                    }
                    sem_e->payload_größe = sem_datentyp_ausrichten(versatz, t_ausr);
                    sem_e->payload_ausrichtung = t_ausr;
                    if (t_anz > 0)
                    {
                        hat_payload = true;
                    }
                } break;

                case SYN_VARIANTE_EINTRAG_FELDER:
                {
                    SEM_datentyp_t* f_schablone = sem_datentyp_schablone(speicher, NULL);
                    SEM_zone_t* f_zone = spf_sem_zone(speicher, syn_e->name, symbol->zone);
                    SEM_symbol_t* f_sym = sem_symbol_zone(
                        speicher, syn_e->spanne, SYM_DATENTYP, SYM_BEHANDELT, syn_e->name, f_zone);
                    f_sym->datentyp = f_schablone;
                    f_schablone->symbol = f_sym;

                    g64 versatz = 0;
                    g64 f_ausr = 1;
                    g32 f_anz = bis_feld_anzahl(syn_e->felder);
                    for (g32 f = 0; f < f_anz; ++f)
                    {
                        Syn_Deklaration* f_dekl = bis_feld_zgr_element(syn_e->felder, f);
                        SEM_datentyp_t* f_dt = sem_spezifizierung_analysieren(
                            speicher, semantik, f_dekl->deklaration->spezifizierung);
                        if (Datentyp_Gültig(f_dt))
                        {
                            sem_datentyp_abschließen(speicher, semantik, f_dt->symbol, f_dt, false);
                        }
                        else
                        {
                            f_dt = semantik->typen.ungültig;
                        }
                        g64 ea = (f_dt != NULL && f_dt->ausrichtung > 0) ? f_dt->ausrichtung : 1;
                        g64 eg = (f_dt != NULL && f_dt->größe > 0) ? f_dt->größe : 0;

                        g32 fn_anz = bis_feld_anzahl(f_dekl->deklaration->namen);
                        for (g32 n = 0; n < fn_anz; ++n)
                        {
                            Syn_Ausdruck* fn_knoten = bis_feld_zgr_element(f_dekl->deklaration->namen, n);
                            BIS_text_t fn = fn_knoten->ausdruck->bezeichner.wert;
                            versatz = sem_datentyp_ausrichten(versatz, ea);
                            if (ea > f_ausr) f_ausr = ea;
                            if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, f_schablone, f_dt, versatz, fn))
                            {
                                spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                                    speicher, semantik->diagnostik, fn_knoten->spanne, fn);
                                continue;
                            }
                            sem_marken_übernehmen(f_schablone, f_dekl);
                            SEM_symbol_t fs = sem_symbol_datentyp(
                                speicher, fn_knoten->spanne, SYM_VARIABLE, SYM_BEHANDELT, fn, f_dt);
                            sem_registrieren_symbol(speicher, semantik, f_zone, fn, &fs);
                            sem_verweis_auf(semantik, fn, fn_knoten->spanne, fn_knoten->spanne, SPF_NAME_FELD, f_dt);
                            versatz += eg;
                        }
                    }

                    f_schablone->ausrichtung = f_ausr;
                    f_schablone->größe = sem_datentyp_ausrichten(versatz, f_ausr);
                    f_schablone->status = SPF_DATENTYP_STATUS_BEHANDELT;
                    f_schablone->ist_abgeschlossen = true;

                    sem_e->felder_schablone = f_schablone;
                    sem_e->payload_größe = f_schablone->größe;
                    sem_e->payload_ausrichtung = f_schablone->ausrichtung;
                    hat_payload = true;
                } break;
            }

            if (sem_e->art == SYN_VARIANTE_EINTRAG_EINZEL)
            {
                sem_umgebung_als_teil_prüfen(speicher, semantik, sem_e->einzel_typ, syn_e->spanne);
            }
            else if (sem_e->art == SYN_VARIANTE_EINTRAG_TUPEL)
            {
                for (g32 t = 0; t < bis_feld_anzahl(sem_e->tupel_typen); ++t)
                {
                    sem_umgebung_als_teil_prüfen(speicher, semantik,
                        *(SEM_datentyp_t**)bis_feld_zgr_element(sem_e->tupel_typen, t), syn_e->spanne);
                }
            }
            else if (sem_e->art == SYN_VARIANTE_EINTRAG_FELDER && sem_e->felder_schablone != NULL)
            {
                BIS_feld_t felder = sem_e->felder_schablone->schablone.eigenschaften;
                for (g32 t = 0; t < bis_feld_anzahl(felder); ++t)
                {
                    SEM_datentyp_schablone_eigenschaft_t* feld = bis_feld_zgr_element(felder, t);
                    sem_umgebung_als_teil_prüfen(speicher, semantik, feld->datentyp, syn_e->spanne);
                }
            }

            if (!sem_datentyp_variante_eintrag_hinzufügen(speicher, datentyp, sem_e))
            {
                spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                    speicher, semantik->diagnostik, syn_e->spanne, syn_e->name);
                continue;
            }

            SEM_symbol_t var_sym = sem_symbol_datentyp(
                speicher, syn_e->spanne, SYM_KONSTANTE, SYM_BEHANDELT, syn_e->name, datentyp);
            SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, symbol->zone, syn_e->name, &var_sym);
            sem_verweis_auf(semantik, syn_e->name, syn_e->spanne, syn_e->spanne, SPF_NAME_VARIANTENFALL, datentyp);
            syn_e->symbol = reg;

            if (sem_e->payload_größe > max_payload)
            {
                max_payload = sem_e->payload_größe;
            }
            if (sem_e->payload_ausrichtung > max_payload_ausr)
            {
                max_payload_ausr = sem_e->payload_ausrichtung;
            }
        }
    }
    sem_zone_verlassen(semantik);

    datentyp->variante.hat_payload = hat_payload;
    if (!hat_payload)
    {
        datentyp->variante.payload_versatz = 0;
        datentyp->ausrichtung = tag_ausr;
        datentyp->größe = tag_größe;
    }
    else if (sem_variante_nische_anwenden(datentyp, var_ausdruck))
    {
        datentyp->variante.payload_versatz = 0;
        datentyp->ausrichtung = 8;
        datentyp->größe = 8;
    }
    else
    {
        g64 gesamt_ausr = tag_ausr > max_payload_ausr ? tag_ausr : max_payload_ausr;
        g64 payload_versatz = sem_datentyp_ausrichten(tag_größe, max_payload_ausr);
        datentyp->variante.payload_versatz = payload_versatz;
        datentyp->ausrichtung = gesamt_ausr;
        datentyp->größe = sem_datentyp_ausrichten(payload_versatz + max_payload, gesamt_ausr);
    }

    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    datentyp->ist_abgeschlossen = true;
    semantik->zone = aufrufer_zone;
    sem_layout_beenden(speicher, semantik);
}

static void
sem_einbettung_prüfen_vorab(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, SPF_spanne_t spanne);

void
sem_schablone_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    Syn_Deklaration* knoten,
    w32 zirkularität_ignorieren)
{
    if (symbol == NULL || knoten == NULL)
    {
        return;
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (datentyp == NULL)
    {
        return;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_BEHANDELT
    ||  (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG && zirkularität_ignorieren))
    {
        return;
    }

    if (datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }

    // Hinter einem Zeiger braucht es das Layout noch nicht (`zirkularität_ignorieren`)
    if (zirkularität_ignorieren && semantik->layout_tiefe > 0)
    {
        sem_layout_aufschieben(speicher, semantik, datentyp);
        return;
    }

    datentyp->status = SPF_DATENTYP_STATUS_IN_BEHANDLUNG;
    semantik->layout_tiefe++;
    SEM_zone_t* aufrufer_zone = semantik->zone;
    if (datentyp->bindungs_zone != NULL)
    {
        semantik->zone = datentyp->bindungs_zone;
        sem_typargumente_vermessen(speicher, semantik, datentyp);
    }

    w32 ist_vereinigung = datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG;
    g64 versatz = 0;
    g64 max_größe = 0;
    g64 max_ausrichtung = 1;

    if (symbol->zone == NULL)
    {
        symbol->zone = spf_sem_zone(speicher, symbol->name, semantik->zone);
    }
    SEM_zone_t* z = symbol->zone;
    z->über = semantik->zone;
    z->nur_mitglieder = true;

    BIS_feld_t eigenschaften_liste = ist_vereinigung
        ? knoten->deklaration->vereinigung.eigenschaften
        : knoten->deklaration->schablone.eigenschaften;

    sem_zone_betreten(speicher, semantik, z);
    {
        g32 anzahl_elemente = bis_feld_anzahl(eigenschaften_liste);
        for (g32 i = 0; i < anzahl_elemente; ++i)
        {
            SYN_knoten_t* eigenschaft = bis_feld_zgr_element(eigenschaften_liste, i);
            g32 anzahl_namen = bis_feld_anzahl(eigenschaft->deklaration->namen);

            for (g32 name_idx = 0; name_idx < anzahl_namen; ++name_idx)
            {
                Syn_Ausdruck* name_knoten = bis_feld_zgr_element(eigenschaft->deklaration->namen, name_idx);
                BIS_text_t name = SynAusdr_Text(name_knoten).wert;

                sem_deklaration_analysieren(speicher, semantik, name, eigenschaft);
                sem_verweis_auf(semantik, name, name_knoten->spanne, name_knoten->spanne, SPF_NAME_FELD,
                    eigenschaft->datentyp);

                SEM_datentyp_t* feld_dt = eigenschaft->datentyp != NULL
                    ? eigenschaft->datentyp
                    : semantik->typen.ungültig;

                g64 feld_ausrichtung = feld_dt->ausrichtung > 0 ? feld_dt->ausrichtung : 1;
                if (feld_ausrichtung > max_ausrichtung)
                {
                    max_ausrichtung = feld_ausrichtung;
                }

                g64 feld_versatz = 0;
                if (!ist_vereinigung)
                {
                    versatz = sem_datentyp_ausrichten(versatz, feld_ausrichtung);
                    feld_versatz = versatz;
                }

                if (!sem_datentyp_schablone_eigenschaft_hinzufügen(
                        speicher, datentyp, feld_dt, feld_versatz, name))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                        speicher, semantik->diagnostik, eigenschaft->spanne, name);
                    continue;
                }

                if (ist_vereinigung)
                {
                    if (feld_dt->größe > max_größe)
                    {
                        max_größe = feld_dt->größe;
                    }
                }
                else
                {
                    versatz += feld_dt->größe;
                }

                sem_marken_übernehmen(datentyp, eigenschaft);
                if (ist_vereinigung)
                {
                    if (name_idx == 0 && Ausdruck_Gültig(eigenschaft->deklaration->initialisierung))
                    {
                        spf_diagnostik_melden_fehler_speicher_sicherheit(
                            speicher, semantik->diagnostik, eigenschaft->deklaration->initialisierung->spanne,
                            bis_text("Felder einer Vereinigung dürfen keinen Standardwert haben."));
                    }
                }
                else
                {
                    sem_feldstandard_übernehmen(speicher, semantik, datentyp, eigenschaft, name_idx == 0);
                }
                if (name_idx == 0)
                {
                    sem_umgebung_als_teil_prüfen(speicher, semantik, feld_dt, eigenschaft->spanne);
                }

                if (eigenschaft->deklaration->ist_eingebettet)
                {
                    if (sem_datentyp_ist_beliebig(feld_dt))
                    {
                        spf_diagnostik_melden_fehler_mit(
                            speicher, semantik->diagnostik, eigenschaft->spanne,
                            bis_text("mit: »Selbst/Beliebig« lässt sich nicht einbetten."));
                    }
                    else if ((feld_dt->art == SPF_DATENTYP_ART_SCHABLONE || feld_dt->art == SPF_DATENTYP_ART_VEREINIGUNG) &&
                             !feld_dt->ist_undurchsichtig && feld_dt != datentyp)
                    {
                        g32 letztes = bis_feld_anzahl(datentyp->schablone.eigenschaften) - 1;
                        SEM_datentyp_schablone_eigenschaft_t* e =
                            bis_feld_zgr_element(datentyp->schablone.eigenschaften, letztes);
                        e->ist_eingebettet = true;
                    }
                    else if (Datentyp_Gültig(feld_dt))
                    {
                        spf_diagnostik_melden_fehler_mit(
                            speicher, semantik->diagnostik, eigenschaft->spanne,
                            bis_text("mit: Nur eine andere Schablone oder Vereinigung kann als Wert eingebettet werden."));
                    }
                }
            }
        }
    }
    sem_zone_verlassen(semantik);

    sem_einbettung_prüfen_vorab(speicher, semantik, datentyp, knoten->spanne);

    datentyp->ausrichtung = max_ausrichtung;
    datentyp->größe = sem_datentyp_ausrichten(ist_vereinigung ? max_größe : versatz, max_ausrichtung);
    datentyp->status = SPF_DATENTYP_STATUS_BEHANDELT;
    datentyp->ist_abgeschlossen = true;
    semantik->zone = aufrufer_zone;
    sem_layout_beenden(speicher, semantik);
}

typedef struct SEM_muster_bindung_eintrag_t
{
    BIS_text_t name;
    SEM_datentyp_t* datentyp;
    SPF_spanne_t spanne;
    SYN_muster_knoten_t* knoten;
} SEM_muster_bindung_eintrag_t;

// `weiche art { EINS => … }`: Ein bloßer Name ist immer eine neue Bindung, auch wenn eine Konstante so heißt. Bei der
// Kurzform `{ /breite }` und bei `als` ist klar, dass gebunden wird
static void
sem_muster_verdeckte_konstante_melden(BIS_speicher_t* speicher, SEM_t* semantik, const SYN_muster_knoten_t* muster)
{
    if (muster->bindung.ist_feldname)
    {
        return;
    }
    BIS_text_t name = muster->bindung.name;
    const SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(semantik->zone, name, true);
    // Auch Parameter, `für`-Elemente und Bindungen sind SYM_KONSTANTE, haben aber keinen festen Wert
    if (symbol == NULL || symbol->art != SYM_KONSTANTE || symbol->ist_mit_fall ||
        !(symbol->hat_konst_wert || symbol->konst_ausdruck != NULL ||
          (symbol->knoten != NULL && symbol->knoten->art == AST_KNOTEN_DEKLARATION_KONSTANTE)))
    {
        return;
    }
    BIS_text_t text = sem_texte_verbinden(speicher, bis_text("Ein bloßer Name im Muster bindet eine Variable und passt "
        "auf alles; mit der Konstanten »"), name);
    text = sem_texte_verbinden(speicher, text, bis_text("« wird hier nicht verglichen. Vergleichen lässt sie sich als "
        "»Modul/NAME« oder »Typ/NAME« oder mit einer Bedingung: »x wenn x == "));
    text = sem_texte_verbinden(speicher, sem_texte_verbinden(speicher, text, name),
        bis_text(" => …«. Soll es eine Variable sein, gib ihr einen anderen Namen."));
    spf_diagnostik_melden_warnung_einmal(
        speicher, semantik->diagnostik, muster->spanne, text, SPF_FEHLER_KENNUNG_KONSTANTE_VERDECKT);
}

static void
sem_muster_knoten_analysieren_intern(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_muster_knoten_t* muster,
    SEM_datentyp_t* datentyp,
    BIS_Feld(SEM_muster_bindung_eintrag_t*)* sammler)
{
    if (muster == NULL)
    {
        return;
    }

    muster->datentyp = datentyp;

    switch (muster->art)
    {
        case SYN_MUSTER_UNGÜLTIG:
        case SYN_MUSTER_SONST:
        case SYN_MUSTER_PLATZHALTER:
            break;

        case SYN_MUSTER_LITERAL:
        {
            SYN_knoten_t* lit = muster->literal.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, lit, datentyp);
            if (Datentyp_Gültig(datentyp) && Datentyp_Gültig(lit->datentyp) &&
                !sem_datentypen_kompatibel(datentyp, lit->datentyp, false))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, muster->spanne, datentyp, lit->datentyp);
            }
            muster->datentyp = lit->datentyp;
        } break;

        case SYN_MUSTER_BEREICH:
        {
            if (Datentyp_Gültig(datentyp) && !sem_datentyp_ist_ganzzahl(datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, muster->spanne);
            }
            g64 min_v = 0, max_v = 0;
            w32 hat_min = false, hat_max = false;
            if (muster->bereich.min != NULL)
            {
                sem_ausdruck_analysieren(speicher, semantik, muster->bereich.min, datentyp);
                hat_min = sem_konstante_ganzzahl_auswerten(muster->bereich.min, &min_v);
                if (!hat_min)
                {
                    spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                        speicher, semantik->diagnostik, muster->bereich.min->spanne, muster->bereich.min);
                }
            }
            if (muster->bereich.max != NULL)
            {
                sem_ausdruck_analysieren(speicher, semantik, muster->bereich.max, datentyp);
                hat_max = sem_konstante_ganzzahl_auswerten(muster->bereich.max, &max_v);
                if (!hat_max)
                {
                    spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                        speicher, semantik->diagnostik, muster->bereich.max->spanne, muster->bereich.max);
                }
            }
            if (hat_min && hat_max)
            {
                w32 leer = sem_datentyp_ist_vorzeichenlos(datentyp)
                    ? ((muster->bereich.inklusiv && (n64)min_v > (n64)max_v) ||
                       (!muster->bereich.inklusiv && (n64)min_v >= (n64)max_v))
                    : ((muster->bereich.inklusiv && min_v > max_v) ||
                       (!muster->bereich.inklusiv && min_v >= max_v));
                if (leer)
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, muster->spanne,
                        bis_text("Leerer oder umgekehrter Bereich im weiche-Muster."));
                }
            }
        } break;

        case SYN_MUSTER_BINDUNG:
        {
            SEM_datentyp_t* bind_dt = sem_typ_konkretisieren(semantik, datentyp);
            if (bind_dt == NULL) bind_dt = semantik->typen.ungültig;
            muster->datentyp = bind_dt;
            if (sem_mit_fall_im_muster_melden(speicher, semantik, muster, bind_dt))
            {
                break;
            }
            sem_muster_verdeckte_konstante_melden(speicher, semantik, muster);

            if (sammler != NULL)
            {
                SEM_muster_bindung_eintrag_t* e = speicher->Anfordern(speicher, sizeof(SEM_muster_bindung_eintrag_t));
                e->name = muster->bindung.name;
                e->datentyp = bind_dt;
                e->spanne = muster->spanne;
                e->knoten = muster;
                bis_feld_zgr_hinzufügen(speicher, sammler, e);
            }
            else
            {
                // Gebundene Muster-Variablen sind standardmaessig unveraenderlich (SYM_KONSTANTE)
                SEM_symbol_t sym = sem_symbol_datentyp(
                    speicher, muster->spanne, SYM_KONSTANTE, SYM_BEHANDELT, muster->bindung.name, bind_dt);
                muster->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
                if (muster->symbol == NULL)
                {
                    spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                        speicher, semantik->diagnostik, muster->spanne, muster->bindung.name);
                }
            }
        } break;

        case SYN_MUSTER_ALS:
        {
            sem_muster_knoten_analysieren_intern(speicher, semantik, muster->als.innen, datentyp, sammler);
            SEM_datentyp_t* bind_dt = sem_typ_konkretisieren(semantik, datentyp);
            if (bind_dt == NULL) bind_dt = semantik->typen.ungültig;
            muster->datentyp = bind_dt;

            if (sammler != NULL)
            {
                SEM_muster_bindung_eintrag_t* e = speicher->Anfordern(speicher, sizeof(SEM_muster_bindung_eintrag_t));
                e->name = muster->als.name;
                e->datentyp = bind_dt;
                e->spanne = muster->spanne;
                e->knoten = muster;
                bis_feld_zgr_hinzufügen(speicher, sammler, e);
            }
            else
            {
                SEM_symbol_t sym = sem_symbol_datentyp(
                    speicher, muster->spanne, SYM_KONSTANTE, SYM_BEHANDELT, muster->als.name, bind_dt);
                muster->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
                if (muster->symbol == NULL)
                {
                    spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                        speicher, semantik->diagnostik, muster->spanne, muster->als.name);
                }
            }
        } break;

        case SYN_MUSTER_VARIANTE:
        {
            SEM_datentyp_t* var_dt = NULL;
            if (muster->variante.ist_kurzform)
            {
                if (Datentyp_Gültig(datentyp) && datentyp->art == SPF_DATENTYP_ART_VARIANTE)
                {
                    var_dt = datentyp;
                }
                else
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, muster->spanne,
                        bis_text("Kurzform-Variantenmuster '/...' erfordert einen bekannten variante-Typ."));
                    return;
                }
            }
            else
            {
                SEM_symbol_t* typ_sym = sem_bezeichner_analysieren(speicher, semantik, muster->variante.typ_name);
                if (!muster->variante.hat_klammern && !muster->variante.hat_felder &&
                    Symbol_Gültig(typ_sym) &&
                    (typ_sym->art == SYM_MODUL ||
                     (typ_sym->art == SYM_DATENTYP && Datentyp_Gültig(typ_sym->datentyp) &&
                      typ_sym->datentyp->art != SPF_DATENTYP_ART_VARIANTE)))
                {
                    SYN_knoten_t* b_k = syn_ausdruck_bezeichner(speicher, muster->spanne, muster->variante.typ_name);
                    SYN_knoten_t* e_k = syn_ausdruck_bezeichner(speicher, muster->spanne, muster->variante.variante_name);
                    SYN_knoten_t* lit = syn_ausdruck_eigenschaft(speicher, muster->spanne, b_k, e_k);
                    muster->art = SYN_MUSTER_LITERAL;
                    muster->literal.ausdruck = lit;
                    sem_muster_knoten_analysieren_intern(speicher, semantik, muster, datentyp, sammler);
                    return;
                }
                if (!Symbol_Gültig(typ_sym) || !Datentyp_Gültig(typ_sym->datentyp) ||
                    typ_sym->datentyp->art != SPF_DATENTYP_ART_VARIANTE)
                {
                    spf_diagnostik_melden_fehler_unbekannter_datentyp(
                        speicher, semantik->diagnostik, muster->spanne, muster->variante.typ_name);
                    sem_korrektur_name(speicher, semantik, semantik->zone, muster->variante.typ_name, true);
                    return;
                }
                var_dt = typ_sym->datentyp;
                sem_verweis(semantik, muster->spanne, typ_sym);
                if (Datentyp_Gültig(datentyp) && !sem_datentypen_kompatibel(datentyp, var_dt, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, muster->spanne, datentyp, var_dt);
                }
            }

            sem_datentyp_abschließen(speicher, semantik, var_dt->symbol, var_dt, false);
            muster->datentyp = var_dt;

            g32 idx = sem_datentyp_variante_suchen(var_dt, muster->variante.variante_name);
            if (idx < 0)
            {
                spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                    speicher, semantik->diagnostik, muster->spanne, var_dt->symbol, muster->variante.variante_name);
                return;
            }

            muster->variante.aufgelöster_index = idx;
            SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, idx);
            if (var_dt->symbol != NULL && var_dt->symbol->zone != NULL)
            {
                muster->symbol = spf_sem_zone_symbol_suchen(var_dt->symbol->zone, eintrag->name, false);
                sem_verweis(semantik, muster->spanne, muster->symbol);
            }

            switch (eintrag->art)
            {
                case SYN_VARIANTE_EINTRAG_BEDINGT: break; // vorher flachgelegt
                case SYN_VARIANTE_EINTRAG_EINHEIT:
                {
                    if (muster->variante.hat_klammern || muster->variante.hat_felder)
                    {
                        spf_diagnostik_melden_fehler_variante(
                            speicher, semantik->diagnostik, muster->spanne,
                            bis_text("Einheits-Variante trägt keine Payload-Werte."));
                    }
                } break;

                case SYN_VARIANTE_EINTRAG_EINZEL:
                {
                    if (muster->variante.hat_felder)
                    {
                        spf_diagnostik_melden_fehler_variante(
                            speicher, semantik->diagnostik, muster->spanne,
                            bis_text("Einzel-Payload-Variante wird mit '(...)' destrukturiert, nicht mit '{ ... }'."));
                        return;
                    }
                    if (!muster->variante.hat_klammern || bis_feld_anzahl(muster->variante.positionale) != 1)
                    {
                        spf_diagnostik_melden_fehler_variante(
                            speicher, semantik->diagnostik, muster->spanne,
                            bis_text("Einzel-Payload-Variante erwartet genau 1 Untermuster in '(...)'."));
                        return;
                    }
                    SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->variante.positionale, 0);
                    sem_muster_knoten_analysieren_intern(speicher, semantik, sub, eintrag->einzel_typ, sammler);
                } break;

                case SYN_VARIANTE_EINTRAG_TUPEL:
                {
                    g32 erwartet_anz = bis_feld_anzahl(eintrag->tupel_typen);
                    g32 gegeben_anz = bis_feld_anzahl(muster->variante.positionale);
                    if (!muster->variante.hat_klammern || gegeben_anz != erwartet_anz)
                    {
                        spf_diagnostik_melden_fehler_variante(
                            speicher, semantik->diagnostik, muster->spanne,
                            bis_text("Anzahl der Tupel-Untermuster stimmt nicht mit der Variante überein."));
                        return;
                    }
                    for (g32 k = 0; k < erwartet_anz; ++k)
                    {
                        SEM_datentyp_t* t_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(eintrag->tupel_typen, k);
                        SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->variante.positionale, k);
                        sem_muster_knoten_analysieren_intern(speicher, semantik, sub, t_dt, sammler);
                    }
                } break;

                case SYN_VARIANTE_EINTRAG_FELDER:
                {
                    if (!muster->variante.hat_felder || eintrag->felder_schablone == NULL)
                    {
                        spf_diagnostik_melden_fehler_variante(
                            speicher, semantik->diagnostik, muster->spanne,
                            bis_text("Benamte Felder-Variante erfordert '{ /feld = ... }' Destrukturierung."));
                        return;
                    }
                    SEM_datentyp_t* fs = eintrag->felder_schablone;
                    g32 f_anz = bis_feld_anzahl(muster->variante.felder);
                    g32 s_anz = bis_feld_anzahl(fs->schablone.eigenschaften);
                    for (g32 k = 0; k < f_anz; ++k)
                    {
                        SYN_muster_feld_t* mf = bis_feld_zgr_element(muster->variante.felder, k);
                        SEM_datentyp_schablone_eigenschaft_t* gefunden = NULL;
                        for (g32 j = 0; j < s_anz; ++j)
                        {
                            SEM_datentyp_schablone_eigenschaft_t* se = bis_feld_zgr_element(fs->schablone.eigenschaften, j);
                            if (bis_text_ist_gleich(se->name, mf->name))
                            {
                                gefunden = se;
                                break;
                            }
                        }
                        if (gefunden == NULL)
                        {
                            spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                                speicher, semantik->diagnostik, mf->spanne, fs->symbol, mf->name);
                            continue;
                        }
                        sem_verweis_glied(semantik, fs, mf->name, mf->spanne);
                        sem_muster_knoten_analysieren_intern(speicher, semantik, mf->muster, gefunden->datentyp, sammler);
                    }
                    if (!muster->variante.hat_rest && f_anz < s_anz)
                    {
                        spf_diagnostik_melden_fehler_variante(
                            speicher, semantik->diagnostik, muster->spanne,
                            bis_text("Nicht alle Felder der Variante gematcht; nutze '..' um übrige Felder zu ignorieren."));
                        spf_diagnostik_korrektur(speicher, semantik->diagnostik, SPF_KORREKTUR_REST);
                    }
                } break;
            }
        } break;

        case SYN_MUSTER_SCHABLONE:
        {
            SEM_datentyp_t* schablone = datentyp;
            if (muster->schablone.typ_name.größe > 0)
            {
                SEM_symbol_t* tsym = sem_bezeichner_analysieren(speicher, semantik, muster->schablone.typ_name);
                if (!Symbol_Gültig(tsym) || !Datentyp_Gültig(tsym->datentyp) ||
                    tsym->datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
                {
                    spf_diagnostik_melden_fehler_unbekannter_datentyp(
                        speicher, semantik->diagnostik, muster->spanne, muster->schablone.typ_name);
                    sem_korrektur_name(speicher, semantik, semantik->zone, muster->schablone.typ_name, true);
                    return;
                }
                schablone = tsym->datentyp;
                sem_verweis(semantik, muster->spanne, tsym);
                if (Datentyp_Gültig(datentyp) && !sem_datentypen_kompatibel(datentyp, schablone, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, muster->spanne, datentyp, schablone);
                }
            }

            if (schablone == NULL || schablone->art != SPF_DATENTYP_ART_SCHABLONE)
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, muster->spanne,
                    bis_text("Schablonen-Muster '{ ... }' erfordert eine Schablone als Zieltyp."));
                return;
            }
            sem_datentyp_abschließen(speicher, semantik, schablone->symbol, schablone, false);
            muster->datentyp = schablone;
            sem_erbe_muster_gruppieren(speicher, semantik, muster, schablone);

            g32 f_anz = bis_feld_anzahl(muster->schablone.felder);
            g32 s_anz = bis_feld_anzahl(schablone->schablone.eigenschaften);
            for (g32 k = 0; k < f_anz; ++k)
            {
                SYN_muster_feld_t* mf = bis_feld_zgr_element(muster->schablone.felder, k);
                SEM_datentyp_schablone_eigenschaft_t* gefunden = NULL;
                for (g32 j = 0; j < s_anz; ++j)
                {
                    SEM_datentyp_schablone_eigenschaft_t* se = bis_feld_zgr_element(schablone->schablone.eigenschaften, j);
                    if (bis_text_ist_gleich(se->name, mf->name))
                    {
                        gefunden = se;
                        break;
                    }
                }
                if (gefunden == NULL)
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher, semantik->diagnostik, mf->spanne, schablone->symbol, mf->name);
                    continue;
                }
                if (!mf->muster->ist_einbettung) // sonst steht dort das geerbte Feld
                {
                    sem_verweis_glied(semantik, schablone, mf->name, mf->spanne);
                }
                sem_muster_knoten_analysieren_intern(speicher, semantik, mf->muster, gefunden->datentyp, sammler);
            }
            if (!muster->schablone.hat_rest && f_anz < s_anz)
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, muster->spanne,
                    bis_text("Nicht alle Felder der Schablone gematcht; nutze '..' um übrige Felder zu ignorieren."));
                spf_diagnostik_korrektur(speicher, semantik->diagnostik, SPF_KORREKTUR_REST);
            }
        } break;

        case SYN_MUSTER_FELD:
        {
            if (datentyp == NULL || datentyp->art != SPF_DATENTYP_ART_FELD)
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, muster->spanne,
                    bis_text("Feld-Muster '[...]' erfordert einen Feld-Typ."));
                return;
            }
            g32 elem_anz = bis_feld_anzahl(muster->sammlung.elemente);
            if (datentyp->feld.anzahl >= 0)
            {
                if ((!muster->sammlung.hat_rest && (g64)elem_anz != datentyp->feld.anzahl) ||
                    (muster->sammlung.hat_rest && (g64)elem_anz > datentyp->feld.anzahl))
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, muster->spanne,
                        bis_text("Länge des Feld-Musters stimmt nicht mit der Feldgröße überein."));
                }
            }
            for (g32 k = 0; k < elem_anz; ++k)
            {
                SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->sammlung.elemente, k);
                sem_muster_knoten_analysieren_intern(speicher, semantik, sub, datentyp->feld.basis, sammler);
            }
        } break;

        case SYN_MUSTER_TUPEL:
        {
            g32 elem_anz = bis_feld_anzahl(muster->sammlung.elemente);
            for (g32 k = 0; k < elem_anz; ++k)
            {
                SYN_muster_knoten_t* sub = bis_feld_zgr_element(muster->sammlung.elemente, k);
                sem_muster_knoten_analysieren_intern(speicher, semantik, sub, datentyp, sammler);
            }
        } break;

        case SYN_MUSTER_ODER:
        {
            g32 alt_anz = bis_feld_anzahl(muster->oder.alternativen);
            if (alt_anz <= 0)
            {
                break;
            }

            BIS_feld_t* alt_bindungen = speicher->Anfordern(speicher, (g64)alt_anz * sizeof(BIS_feld_t));
            for (g32 i = 0; i < alt_anz; ++i)
            {
                alt_bindungen[i] = bis_feld_zgr(speicher, sizeof(SEM_muster_bindung_eintrag_t));
                SYN_muster_knoten_t* alt = bis_feld_zgr_element(muster->oder.alternativen, i);
                sem_muster_knoten_analysieren_intern(speicher, semantik, alt, datentyp, &alt_bindungen[i]);
            }

            // Alle Alternativen muessen exakt dieselben Variablennamen & kompatible Typen binden
            g32 basis_anz = bis_feld_anzahl(alt_bindungen[0]);
            for (g32 i = 1; i < alt_anz; ++i)
            {
                g32 cur_anz = bis_feld_anzahl(alt_bindungen[i]);
                for (g32 b = 0; b < basis_anz; ++b)
                {
                    SEM_muster_bindung_eintrag_t* eb = bis_feld_zgr_element(alt_bindungen[0], b);
                    SEM_muster_bindung_eintrag_t* gefunden = NULL;
                    for (g32 c = 0; c < cur_anz; ++c)
                    {
                        SEM_muster_bindung_eintrag_t* ec = bis_feld_zgr_element(alt_bindungen[i], c);
                        if (bis_text_ist_gleich(eb->name, ec->name))
                        {
                            gefunden = ec;
                            break;
                        }
                    }
                    if (gefunden == NULL ||
                        !sem_datentypen_kompatibel(eb->datentyp, gefunden->datentyp, false) ||
                        !sem_datentypen_kompatibel(gefunden->datentyp, eb->datentyp, false))
                    {
                        spf_diagnostik_melden_fehler_muster_oder_bindung(
                            speicher, semantik->diagnostik, muster->spanne, eb->name);
                    }
                }
                for (g32 c = 0; c < cur_anz; ++c)
                {
                    SEM_muster_bindung_eintrag_t* ec = bis_feld_zgr_element(alt_bindungen[i], c);
                    w32 in_basis = false;
                    for (g32 b = 0; b < basis_anz; ++b)
                    {
                        SEM_muster_bindung_eintrag_t* eb = bis_feld_zgr_element(alt_bindungen[0], b);
                        if (bis_text_ist_gleich(eb->name, ec->name))
                        {
                            in_basis = true;
                            break;
                        }
                    }
                    if (!in_basis)
                    {
                        spf_diagnostik_melden_fehler_muster_oder_bindung(
                            speicher, semantik->diagnostik, ec->spanne, ec->name);
                    }
                }
            }

            // Einheitliche Symbole registrieren (oder an aeusseren Sammler weiterreichen)
            for (g32 b = 0; b < basis_anz; ++b)
            {
                SEM_muster_bindung_eintrag_t* eb = bis_feld_zgr_element(alt_bindungen[0], b);
                if (sammler != NULL)
                {
                    bis_feld_zgr_hinzufügen(speicher, sammler, eb);
                }
                else
                {
                    SEM_symbol_t sym = sem_symbol_datentyp(
                        speicher, eb->spanne, SYM_KONSTANTE, SYM_BEHANDELT, eb->name, eb->datentyp);
                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, eb->spanne, eb->name);
                        continue;
                    }
                    bis_feld_zgr_hinzufügen(speicher, &muster->oder.gemeinsame_symbole, &reg);

                    // Allen passenden Bindungs-Knoten ueber alle Alternativen dasselbe Symbol zuweisen!
                    for (g32 i = 0; i < alt_anz; ++i)
                    {
                        g32 cur_anz = bis_feld_anzahl(alt_bindungen[i]);
                        for (g32 c = 0; c < cur_anz; ++c)
                        {
                            SEM_muster_bindung_eintrag_t* ec = bis_feld_zgr_element(alt_bindungen[i], c);
                            if (bis_text_ist_gleich(ec->name, eb->name) && ec->knoten != NULL)
                            {
                                ec->knoten->symbol = reg;
                                sem_verweis(semantik, ec->spanne, reg);
                            }
                        }
                    }
                }
            }
        } break;
    }
}

void
sem_muster_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_muster_knoten_t* muster,
    SEM_datentyp_t* datentyp)
{
    sem_muster_knoten_analysieren_intern(speicher, semantik, muster, datentyp, NULL);
}

// --- Erschoepfungspruefung (Exhaustiveness Checking) ---
static w32
sem_datentyp_ist_sicht(const SEM_datentyp_t* dt)
{
    return dt != NULL && dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl < 0;
}

static w32
sem_muster_ist_unbedingt(SYN_muster_knoten_t* m)
{
    if (m == NULL) return false;
    switch (m->art)
    {
        case SYN_MUSTER_SONST:
        case SYN_MUSTER_PLATZHALTER:
        case SYN_MUSTER_BINDUNG:
            return true;
        case SYN_MUSTER_ALS:
            return sem_muster_ist_unbedingt(m->als.innen);
        case SYN_MUSTER_ODER:
        {
            g32 anz = bis_feld_anzahl(m->oder.alternativen);
            for (g32 i = 0; i < anz; ++i)
            {
                if (sem_muster_ist_unbedingt(bis_feld_zgr_element(m->oder.alternativen, i)))
                {
                    return true;
                }
            }
            return false;
        }
        case SYN_MUSTER_SCHABLONE:
        {
            g32 anz = bis_feld_anzahl(m->schablone.felder);
            for (g32 i = 0; i < anz; ++i)
            {
                SYN_muster_feld_t* f = bis_feld_zgr_element(m->schablone.felder, i);
                if (!sem_muster_ist_unbedingt(f->muster))
                {
                    return false;
                }
            }
            return true;
        }
        case SYN_MUSTER_FELD:
        case SYN_MUSTER_TUPEL:
        {
            g32 anz = bis_feld_anzahl(m->sammlung.elemente);
            // Eine Sicht kann jede Länge haben: Nur `[..]` trifft alle
            if (sem_datentyp_ist_sicht(m->datentyp) && !(m->sammlung.hat_rest && anz == 0))
            {
                return false;
            }
            for (g32 i = 0; i < anz; ++i)
            {
                if (!sem_muster_ist_unbedingt(bis_feld_zgr_element(m->sammlung.elemente, i)))
                {
                    return false;
                }
            }
            return true;
        }
        default:
            return false;
    }
}

typedef struct SEM_intervall_t
{
    g64 von;
    g64 bis;
} SEM_intervall_t;

static void
sem_ganzzahl_grenzen(SEM_datentyp_t* dt, g64* min_v, g64* max_v)
{
    w32 u = sem_datentyp_ist_vorzeichenlos(dt);
    g64 g = dt != NULL ? dt->größe : 4;
    if (u)
    {
        *min_v = 0;
        if (g == 1)      *max_v = 255;
        else if (g == 2) *max_v = 65535;
        else if (g == 4) *max_v = 4294967295LL;
        else             *max_v = INT64_MAX;
    }
    else
    {
        if (g == 1)      { *min_v = -128;        *max_v = 127; }
        else if (g == 2) { *min_v = -32768;      *max_v = 32767; }
        else if (g == 4) { *min_v = -2147483648LL; *max_v = 2147483647LL; }
        else             { *min_v = INT64_MIN;   *max_v = INT64_MAX; }
    }
}

static void
sem_sammle_intervall(
    BIS_speicher_t* speicher,
    SYN_muster_knoten_t* m,
    g64 typ_min,
    g64 typ_max,
    BIS_Feld(SEM_intervall_t)* intervalle)
{
    if (m == NULL) return;
    if (m->art == SYN_MUSTER_ALS)
    {
        sem_sammle_intervall(speicher, m->als.innen, typ_min, typ_max, intervalle);
        return;
    }
    if (m->art == SYN_MUSTER_ODER)
    {
        g32 anz = bis_feld_anzahl(m->oder.alternativen);
        for (g32 i = 0; i < anz; ++i)
        {
            sem_sammle_intervall(speicher, bis_feld_zgr_element(m->oder.alternativen, i), typ_min, typ_max, intervalle);
        }
        return;
    }
    if (m->art == SYN_MUSTER_LITERAL)
    {
        g64 v = 0;
        if (sem_konstante_ganzzahl_auswerten(m->literal.ausdruck, &v))
        {
            SEM_intervall_t iv = { .von = v, .bis = v };
            bis_feld_zgr_hinzufügen(speicher, intervalle, &iv);
        }
    }
    else if (m->art == SYN_MUSTER_BEREICH)
    {
        g64 lo = typ_min;
        g64 hi = typ_max;
        if (m->bereich.min != NULL && !sem_konstante_ganzzahl_auswerten(m->bereich.min, &lo))
        {
            return;
        }
        if (m->bereich.max != NULL)
        {
            if (!sem_konstante_ganzzahl_auswerten(m->bereich.max, &hi))
            {
                return;
            }
            if (!m->bereich.inklusiv)
            {
                if (hi == INT64_MIN) return;
                hi -= 1;
            }
        }
        if (lo < typ_min) lo = typ_min;
        if (hi > typ_max) hi = typ_max;
        if (lo <= hi)
        {
            SEM_intervall_t iv = { .von = lo, .bis = hi };
            bis_feld_zgr_hinzufügen(speicher, intervalle, &iv);
        }
    }
}

static void
sem_sammle_bool(SYN_muster_knoten_t* m, SEM_t* semantik, w32* hat_wahr, w32* hat_unwahr)
{
    if (m == NULL) return;
    if (m->art == SYN_MUSTER_ALS)
    {
        sem_sammle_bool(m->als.innen, semantik, hat_wahr, hat_unwahr);
    }
    else if (m->art == SYN_MUSTER_ODER)
    {
        g32 anz = bis_feld_anzahl(m->oder.alternativen);
        for (g32 i = 0; i < anz; ++i)
        {
            sem_sammle_bool(bis_feld_zgr_element(m->oder.alternativen, i), semantik, hat_wahr, hat_unwahr);
        }
    }
    else if (m->art == SYN_MUSTER_LITERAL && m->literal.ausdruck != NULL)
    {
        if (m->literal.ausdruck->symbol == semantik->typen.symbol_wahr) *hat_wahr = true;
        if (m->literal.ausdruck->symbol == semantik->typen.symbol_unwahr) *hat_unwahr = true;
    }
}

// Trifft das Muster jede Sicht mit `länge` Elementen?
static w32
sem_muster_deckt_länge(SYN_muster_knoten_t* m, g32 länge)
{
    if (m == NULL) return false;
    if (m->art == SYN_MUSTER_ALS)
    {
        return sem_muster_deckt_länge(m->als.innen, länge);
    }
    if (m->art == SYN_MUSTER_ODER)
    {
        for (g32 i = 0; i < bis_feld_anzahl(m->oder.alternativen); ++i)
        {
            if (sem_muster_deckt_länge(bis_feld_zgr_element(m->oder.alternativen, i), länge))
            {
                return true;
            }
        }
        return false;
    }
    if (m->art != SYN_MUSTER_FELD)
    {
        return sem_muster_ist_unbedingt(m);
    }
    g32 anz = bis_feld_anzahl(m->sammlung.elemente);
    if (m->sammlung.hat_rest ? länge < anz : länge != anz)
    {
        return false;
    }
    for (g32 i = 0; i < anz; ++i)
    {
        if (!sem_muster_ist_unbedingt(bis_feld_zgr_element(m->sammlung.elemente, i)))
        {
            return false;
        }
    }
    return true;
}

// Die meisten Elemente, die ein Feldmuster darin nennt
static g32
sem_muster_größte_länge(SYN_muster_knoten_t* m)
{
    if (m == NULL) return 0;
    if (m->art == SYN_MUSTER_ALS)
    {
        return sem_muster_größte_länge(m->als.innen);
    }
    if (m->art == SYN_MUSTER_ODER)
    {
        g32 erg = 0;
        for (g32 i = 0; i < bis_feld_anzahl(m->oder.alternativen); ++i)
        {
            g32 länge = sem_muster_größte_länge(bis_feld_zgr_element(m->oder.alternativen, i));
            erg = länge > erg ? länge : erg;
        }
        return erg;
    }
    return m->art == SYN_MUSTER_FELD ? bis_feld_anzahl(m->sammlung.elemente) : 0;
}

// `[] => … [erster; ..] => …`: Jede Länge ist abgedeckt. Ab der größten genannten hilft nur noch `..`, eine Länge darüber
// steht deshalb für alle weiteren
static w32
sem_sicht_ist_abgedeckt(BIS_feld_t arme)
{
    g32 bis = 0;
    for (g32 i = 0; i < bis_feld_anzahl(arme); ++i)
    {
        SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
        g32 länge = arm != NULL && arm->wächter == NULL ? sem_muster_größte_länge(arm->muster) : 0;
        bis = länge > bis ? länge : bis;
    }
    for (g32 länge = 0; länge <= bis + 1; ++länge)
    {
        w32 gedeckt = false;
        for (g32 i = 0; i < bis_feld_anzahl(arme) && !gedeckt; ++i)
        {
            SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
            gedeckt = arm != NULL && arm->wächter == NULL && sem_muster_deckt_länge(arm->muster, länge);
        }
        if (!gedeckt)
        {
            return false;
        }
    }
    return true;
}

static w32
sem_variante_muster_deckt_payload(SYN_muster_knoten_t* m, SEM_datentyp_variante_eintrag_t* eintrag)
{
    if (eintrag->art == SYN_VARIANTE_EINTRAG_EINHEIT)
    {
        return true;
    }
    if (eintrag->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        return bis_feld_anzahl(m->variante.positionale) == 1 &&
               sem_muster_ist_unbedingt(bis_feld_zgr_element(m->variante.positionale, 0));
    }
    if (eintrag->art == SYN_VARIANTE_EINTRAG_TUPEL)
    {
        g32 anz = bis_feld_anzahl(m->variante.positionale);
        for (g32 i = 0; i < anz; ++i)
        {
            if (!sem_muster_ist_unbedingt(bis_feld_zgr_element(m->variante.positionale, i)))
            {
                return false;
            }
        }
        return true;
    }
    if (eintrag->art == SYN_VARIANTE_EINTRAG_FELDER)
    {
        g32 anz = bis_feld_anzahl(m->variante.felder);
        for (g32 i = 0; i < anz; ++i)
        {
            SYN_muster_feld_t* mf = bis_feld_zgr_element(m->variante.felder, i);
            if (!sem_muster_ist_unbedingt(mf->muster))
            {
                return false;
            }
        }
        return true;
    }
    return false;
}

static void
sem_sammle_varianten_abdeckung(
    SYN_muster_knoten_t* m,
    SEM_datentyp_t* var_dt,
    w32* abgedeckt,
    g32 var_anz)
{
    if (m == NULL) return;
    if (m->art == SYN_MUSTER_ALS)
    {
        sem_sammle_varianten_abdeckung(m->als.innen, var_dt, abgedeckt, var_anz);
    }
    else if (m->art == SYN_MUSTER_ODER)
    {
        g32 anz = bis_feld_anzahl(m->oder.alternativen);
        for (g32 i = 0; i < anz; ++i)
        {
            sem_sammle_varianten_abdeckung(bis_feld_zgr_element(m->oder.alternativen, i), var_dt, abgedeckt, var_anz);
        }
    }
    else if (m->art == SYN_MUSTER_VARIANTE)
    {
        g32 idx = m->variante.aufgelöster_index;
        if (idx >= 0 && idx < var_anz)
        {
            SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, idx);
            if (sem_variante_muster_deckt_payload(m, eintrag))
            {
                abgedeckt[idx] = true;
            }
        }
    }
}

static void
sem_fall_merken(BIS_speicher_t* speicher, SPF_korrektur_t* k, BIS_text_t muster)
{
    BIS_text_t* ablage = speicher->Anfordern(speicher, sizeof(BIS_text_t));
    if (ablage != NULL)
    {
        *ablage = muster;
        bis_feld_zgr_hinzufügen(speicher, &k->fälle, ablage);
    }
}

// Das Muster, das einen Variantenfall samt beliebiger Nutzdaten trifft
static void
sem_fehlenden_fall_merken(BIS_speicher_t* speicher, SPF_korrektur_t* k, const SEM_datentyp_variante_eintrag_t* e)
{
    g64 platz = e->name.größe + 16 +
        (e->art == SYN_VARIANTE_EINTRAG_TUPEL ? 3 * (g64)bis_feld_anzahl(e->tupel_typen) : 0);
    char* text = speicher->Anfordern(speicher, platz);
    if (text == NULL)
    {
        return;
    }
    int n = snprintf(text, (size_t)platz, "/%.*s", (int)e->name.größe, e->name.daten);
    if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        n += snprintf(text + n, (size_t)(platz - n), "(*)");
    }
    else if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(e->tupel_typen); ++i)
        {
            n += snprintf(text + n, (size_t)(platz - n), "%s*", i == 0 ? "(" : "; ");
        }
        n += snprintf(text + n, (size_t)(platz - n), ")");
    }
    else if (e->art == SYN_VARIANTE_EINTRAG_FELDER)
    {
        n += snprintf(text + n, (size_t)(platz - n), " { .. }");
    }
    sem_fall_merken(speicher, k, bis_text(text));
}

static void
sem_sonst_korrektur(BIS_speicher_t* speicher, SEM_t* semantik)
{
    SPF_korrektur_t* k = spf_diagnostik_korrektur(speicher, semantik->diagnostik, SPF_KORREKTUR_FÄLLE);
    if (k != NULL)
    {
        k->fälle = bis_feld_zgr(speicher, sizeof(BIS_text_t));
        sem_fall_merken(speicher, k, bis_text(SCHLÜSSELWORT_SONST));
    }
}

// Der Zweig hinter einem, der alles trifft. Eine Meldung genügt, auch wenn mehrere folgen
static void
sem_weiche_unerreichbar_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_muster_t* trifft_alles, const SYN_muster_t* danach)
{
    if (danach == NULL || danach->muster == NULL)
    {
        return;
    }
    SPF_spanne_t spanne = trifft_alles->muster->spanne;
    const char* quelle = spf_spanne_daten(spanne);
    BIS_text_t text = bis_text("Dieser Zweig wird nie erreicht: Das Muster davor trifft schon alles.");
    if (quelle != NULL && memchr(quelle, '\n', (size_t)spanne.länge) == NULL)
    {
        text = sem_texte_verbinden(speicher, bis_text("Dieser Zweig wird nie erreicht: »"),
            spf_spanne_text_kopieren(speicher, spanne));
        text = sem_texte_verbinden(speicher, text, bis_text("« davor trifft schon alles."));
    }
    spf_diagnostik_melden_warnung_einmal(
        speicher, semantik->diagnostik, danach->muster->spanne, text, SPF_FEHLER_KENNUNG_ZWEIG_UNERREICHBAR);
}

static void
sem_weiche_erschöpfung_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SPF_spanne_t spanne,
    SEM_datentyp_t* scrutinee_dt,
    BIS_feld_t arme)
{
    if (!Datentyp_Gültig(scrutinee_dt))
    {
        return;
    }

    g32 anz_arme = bis_feld_anzahl(arme);

    // 1. Gibt es einen ungeguardeten unbedingten Arm (sonst, *, Bindung, ...)?
    for (g32 i = 0; i < anz_arme; ++i)
    {
        SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
        if (arm != NULL && arm->wächter == NULL && sem_muster_ist_unbedingt(arm->muster))
        {
            if (i + 1 < anz_arme)
            {
                sem_weiche_unerreichbar_melden(speicher, semantik, arm, bis_feld_zgr_element(arme, i + 1));
            }
            return;
        }
    }

    // 2. Typabhaengige Erschoepfungspruefung (nur ungeguardete Arme zaehlen!)
    if (scrutinee_dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        g32 var_anz = bis_feld_anzahl(scrutinee_dt->variante.einträge);
        if (var_anz == 0)
        {
            return;
        }
        w32* abgedeckt = speicher->Anfordern(speicher, (g64)var_anz * sizeof(w32));
        memset(abgedeckt, 0, (size_t)var_anz * sizeof(w32));

        for (g32 i = 0; i < anz_arme; ++i)
        {
            SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
            if (arm != NULL && arm->wächter == NULL)
            {
                sem_sammle_varianten_abdeckung(arm->muster, scrutinee_dt, abgedeckt, var_anz);
            }
        }

        for (g32 v = 0; v < var_anz; ++v)
        {
            if (!abgedeckt[v])
            {
                SEM_datentyp_variante_eintrag_t* fehlend = bis_feld_zgr_element(scrutinee_dt->variante.einträge, v);
                spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(
                    speicher, semantik->diagnostik, spanne, fehlend->name);
                SPF_korrektur_t* k = spf_diagnostik_korrektur(speicher, semantik->diagnostik, SPF_KORREKTUR_FÄLLE);
                if (k == NULL)
                {
                    return;
                }
                k->fälle = bis_feld_zgr(speicher, sizeof(BIS_text_t));
                for (g32 w = v; w < var_anz; ++w)
                {
                    if (!abgedeckt[w])
                    {
                        sem_fehlenden_fall_merken(
                            speicher, k, bis_feld_zgr_element(scrutinee_dt->variante.einträge, w));
                    }
                }
                return;
            }
        }
        return;
    }

    if (scrutinee_dt->art == SPF_DATENTYP_ART_BOOL)
    {
        w32 hat_wahr = false, hat_unwahr = false;
        for (g32 i = 0; i < anz_arme; ++i)
        {
            SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
            if (arm != NULL && arm->wächter == NULL)
            {
                sem_sammle_bool(arm->muster, semantik, &hat_wahr, &hat_unwahr);
            }
        }
        if (!hat_wahr)
        {
            spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(
                speicher, semantik->diagnostik, spanne, bis_text("wahr"));
        }
        else if (!hat_unwahr)
        {
            spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(
                speicher, semantik->diagnostik, spanne, bis_text("unwahr"));
        }
        if (!hat_wahr || !hat_unwahr)
        {
            SPF_korrektur_t* k = spf_diagnostik_korrektur(speicher, semantik->diagnostik, SPF_KORREKTUR_FÄLLE);
            if (k != NULL)
            {
                k->fälle = bis_feld_zgr(speicher, sizeof(BIS_text_t));
                if (!hat_wahr) sem_fall_merken(speicher, k, bis_text("wahr"));
                if (!hat_unwahr) sem_fall_merken(speicher, k, bis_text("unwahr"));
            }
        }
        return;
    }

    if (scrutinee_dt->art == SPF_DATENTYP_ART_GANZE_ZAHL)
    {
        g64 typ_min = 0, typ_max = 0;
        sem_ganzzahl_grenzen(scrutinee_dt, &typ_min, &typ_max);
        BIS_feld_t intervalle = bis_feld_zgr(speicher, sizeof(SEM_intervall_t));
        for (g32 i = 0; i < anz_arme; ++i)
        {
            SYN_muster_t* arm = bis_feld_zgr_element(arme, i);
            if (arm != NULL && arm->wächter == NULL)
            {
                sem_sammle_intervall(speicher, arm->muster, typ_min, typ_max, &intervalle);
            }
        }

        g32 iv_anz = bis_feld_anzahl(intervalle);
        if (iv_anz > 0)
        {
            SEM_intervall_t* arr = speicher->Anfordern(speicher, (g64)iv_anz * sizeof(SEM_intervall_t));
            for (g32 i = 0; i < iv_anz; ++i)
            {
                arr[i] = *(SEM_intervall_t*)bis_feld_zgr_element(intervalle, i);
            }
            // Einfaches Insertion-Sort nach `von`
            for (g32 i = 1; i < iv_anz; ++i)
            {
                SEM_intervall_t schlüssel = arr[i];
                g32 j = i - 1;
                while (j >= 0 && arr[j].von > schlüssel.von)
                {
                    arr[j + 1] = arr[j];
                    j -= 1;
                }
                arr[j + 1] = schlüssel;
            }
            if (arr[0].von <= typ_min)
            {
                g64 abgedeckt_bis = arr[0].bis;
                for (g32 i = 1; i < iv_anz; ++i)
                {
                    if (abgedeckt_bis == typ_max) break;
                    if (arr[i].von <= abgedeckt_bis + 1)
                    {
                        if (arr[i].bis > abgedeckt_bis)
                        {
                            abgedeckt_bis = arr[i].bis;
                        }
                    }
                    else
                    {
                        break;
                    }
                }
                if (abgedeckt_bis >= typ_max)
                {
                    return;
                }
            }
        }

        spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(
            speicher, semantik->diagnostik, spanne, bis_text("sonst-Zweig fehlt"));
        sem_sonst_korrektur(speicher, semantik);
        return;
    }

    if (sem_datentyp_ist_sicht(scrutinee_dt) && sem_sicht_ist_abgedeckt(arme))
    {
        return;
    }

    // Alle anderen Typen (text, dezimalzahl, schablone mit eingeschraenkten Feldern, ...) erfordern sonst
    spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(
        speicher, semantik->diagnostik, spanne, bis_text("sonst-Zweig fehlt"));
    sem_sonst_korrektur(speicher, semantik);
}

static SEM_datentyp_t*
sem_weiche_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SPF_spanne_t spanne,
    Syn_Ausdruck* ausdruck,
    BIS_feld_t muster_arme,
    SEM_datentyp_t* erwarteter_typ,
    w32 ist_ausdruck,
    SEM_datentyp_t* routine_ziel_typ,
    w32* alle_geben_zurück_erg)
{
    sem_ausdruck_analysieren(speicher, semantik, ausdruck, NULL);
    SEM_datentyp_t* scrutinee_dt = (Ausdruck_Gültig(ausdruck) && Datentyp_Gültig(ausdruck->datentyp))
        ? sem_typ_konkretisieren(semantik, ausdruck->datentyp)
        : NULL;

    SEM_weiche_kontext_t ctx = {
        .erwarteter_typ = erwarteter_typ,
        .ermittelter_typ = NULL,
        .hat_wert = false,
        .ist_ausdruck = ist_ausdruck,
        .über = semantik->weiche_kontext,
    };
    semantik->weiche_kontext = &ctx;

    g32 anzahl_muster = bis_feld_anzahl(muster_arme);
    w32 alle_geben_zurück = anzahl_muster > 0;
    SEM_datentyp_t* ergo_typ = routine_ziel_typ != NULL ? routine_ziel_typ : semantik->aktuelle_routine_rückgabe;

    for (g32 i = 0; i < anzahl_muster; ++i)
    {
        SYN_muster_t* syn_muster = bis_feld_zgr_element(muster_arme, i);

        sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("muster"), semantik->zone));
        {
            sem_muster_analysieren(speicher, semantik, syn_muster->muster, scrutinee_dt);

            if (syn_muster->wächter != NULL)
            {
                sem_ausdruck_analysieren(speicher, semantik, syn_muster->wächter, semantik->typen.bool_typ);
                if (Datentyp_Gültig(syn_muster->wächter->datentyp) &&
                    !sem_wert_ist_bool(speicher, semantik, syn_muster->wächter))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, syn_muster->wächter->spanne,
                        semantik->typen.bool_typ, syn_muster->wächter->datentyp);
                }
            }

            w32 arm_erg = false;
            SYN_knoten_t* arm_anw = syn_muster->anweisung;
            if (ist_ausdruck && arm_anw != NULL && arm_anw->art == AST_KNOTEN_ANWEISUNG_AUSDRUCK)
            {
                Syn_Ausdruck* arm_ausdr = arm_anw->anweisung->ausdruck.ausdruck;
                SEM_datentyp_t* erw = ctx.erwarteter_typ != NULL ? ctx.erwarteter_typ : ctx.ermittelter_typ;
                sem_ausdruck_analysieren(speicher, semantik, arm_ausdr, erw);
                // Eine innere `weiche`, deren Arme alle die Routine verlassen, hat keinen Wert und bestimmt keinen Typ
                w32 ohne_wert = arm_ausdr->art == AST_KNOTEN_AUSDRUCK_WEICHE &&
                    Datentyp_Gültig(arm_ausdr->datentyp) && arm_ausdr->datentyp->art == SPF_DATENTYP_ART_EINHEIT;
                if (Datentyp_Gültig(arm_ausdr->datentyp) && !ohne_wert)
                {
                    if (ctx.ermittelter_typ == NULL)
                    {
                        ctx.ermittelter_typ = ctx.erwarteter_typ != NULL &&
                            sem_datentypen_kompatibel(ctx.erwarteter_typ, arm_ausdr->datentyp, false)
                            ? ctx.erwarteter_typ
                            : sem_typ_konkretisieren(semantik, arm_ausdr->datentyp);
                    }
                    else if (!sem_datentypen_kompatibel(ctx.ermittelter_typ, arm_ausdr->datentyp, false))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, arm_ausdr->spanne, ctx.ermittelter_typ, arm_ausdr->datentyp);
                    }
                    ctx.hat_wert = true;
                }
            }
            else
            {
                arm_erg = sem_anweisung_analysieren(speicher, semantik, arm_anw, ergo_typ);
            }

            alle_geben_zurück = alle_geben_zurück && arm_erg;
        }
        sem_zone_verlassen(semantik);
    }

    semantik->weiche_kontext = ctx.über;

    // Erschoepfungspruefung (immer aktiv!)
    sem_weiche_erschöpfung_prüfen(speicher, semantik, spanne, scrutinee_dt, muster_arme);

    if (alle_geben_zurück_erg != NULL)
    {
        *alle_geben_zurück_erg = alle_geben_zurück;
    }

    if (ist_ausdruck)
    {
        if (ctx.ermittelter_typ != NULL)
        {
            return ctx.ermittelter_typ;
        }
        return erwarteter_typ != NULL ? erwarteter_typ : semantik->typen.einheit;
    }

    return semantik->typen.einheit;
}

void
sem_deklaration_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_text_t name,
    SYN_knoten_t* knoten)
{
    SYN_deklaration_t* deklaration = knoten->deklaration;
    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_KONSTANTE:
        {
            sem_konstante_registrieren(speicher, semantik, semantik->zone, knoten);
            if (knoten->symbol != NULL && knoten->symbol->status == SYM_UNBEHANDELT)
            {
                knoten->symbol->status = SYM_BEHANDELT;
                sem_konstante_analysieren(speicher, semantik, knoten->symbol, knoten);
            }
        } break;

        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            Syn_Spezifizierung* spezifizierung = deklaration->spezifizierung;
            Syn_Ausdruck* syn_init = deklaration->initialisierung;

            SEM_datentyp_t* dt_spez = NULL;
            if (Spezifizierung_Gültig(spezifizierung))
            {
                dt_spez = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung);
                // Ein Feld hat kein Symbol, über einen Alias kann es aber noch unvermessen sein
                if (dt_spez != NULL && (dt_spez->symbol != NULL || dt_spez->art == SPF_DATENTYP_ART_FELD))
                {
                    sem_datentyp_abschließen(speicher, semantik, dt_spez->symbol, dt_spez, false);
                }
            }

            SEM_datentyp_t* dt_init = NULL;
            if (Ausdruck_Gültig(syn_init))
            {
                sem_closure_binden(syn_init);
                sem_ausdruck_analysieren(speicher, semantik, syn_init, dt_spez);
                if (!semantik->marken_aktiv)
                {
                    sem_closure_global_prüfen(speicher, semantik, syn_init);
                }
                if (syn_init->datentyp != NULL)
                {
                    dt_init = syn_init->datentyp;
                    if (dt_init->symbol != NULL)
                    {
                        sem_datentyp_abschließen(speicher, semantik, dt_init->symbol, dt_init, false);
                    }
                }
            }

            if (dt_spez != NULL && dt_init != NULL)
            {
                if (dt_spez->art == SPF_DATENTYP_ART_ZEIGER &&
                    dt_spez->zeiger.basis != NULL &&
                    dt_spez->zeiger.basis->art != SPF_DATENTYP_ART_EINHEIT &&
                    syn_init->symbol == semantik->typen.symbol_nichts)
                {
                    spf_diagnostik_melden_fehler_speicher_sicherheit(
                        speicher, semantik->diagnostik, deklaration->initialisierung->spanne,
                        bis_text("nichts darf keinem Non-Null-Zeiger zugewiesen werden; verwende Option[*T]."));
                }
                else if (!sem_wert_passt(speicher, semantik, dt_spez, syn_init))
                {
                    SPF_spanne_t spanne = deklaration->initialisierung->spanne;
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, spanne, dt_spez, dt_init);
                }
            }

            SEM_datentyp_t* datentyp = dt_spez != NULL
                ? dt_spez
                : sem_typ_konkretisieren(semantik, dt_init);

            if (!Datentyp_Gültig(datentyp))
            {
                datentyp = semantik->typen.ungültig;
            }

            SEM_symbol_t sym = sem_symbol_datentyp(
                speicher, knoten->spanne, SYM_VARIABLE, SYM_BEHANDELT, name, datentyp);

            SEM_symbol_t* sym_zgr = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
            if (!sym_zgr)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, knoten->spanne, name);
            }

            knoten->symbol = sym_zgr;
            knoten->datentyp = datentyp;
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
        case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
        {
            SEM_datentyp_t* datentyp = knoten->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG
                ? sem_datentyp_vereinigung(speicher, knoten)
                : sem_datentyp_schablone(speicher, knoten);
            SEM_symbol_t sym = sem_symbol_datentyp(
                speicher, knoten->spanne, SYM_DATENTYP, SYM_UNBEHANDELT, name, datentyp);
            SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, name, &sym);
            if (reg == NULL)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, knoten->spanne, name);
                break;
            }
            datentyp->symbol = reg;
            knoten->symbol = reg;
            knoten->datentyp = datentyp;
            sem_schablone_analysieren(speicher, semantik, reg, knoten, false);
        } break;

        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            spf_diagnostik_melden_fehler_routinenwert(speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Eine benannte Routine steht nur auf der obersten Ebene. Im Rumpf geht ein Lambda: "
                         "name |= (x | G32) -> G32 { … }."));
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_deklaration(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }
}

SEM_datentyp_t*
sem_spezifizierung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return semantik->typen.ungültig;
    }

    SYN_spezifizierung_t* spezifizierung = knoten->spezifizierung;
    SEM_datentyp_t* erg = semantik->typen.ungültig;
    w32 unter_zeiger = semantik->unter_zeiger;
    semantik->unter_zeiger = false;
    w32 hinter_zeiger = semantik->hinter_zeiger;
    semantik->hinter_zeiger = false;
    switch (knoten->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            BIS_text_t name = spezifizierung->bezeichner.name;
            SEM_symbol_t* symbol = hinter_zeiger
                ? sem_zeigerziel_analysieren(speicher, semantik, name)
                : sem_bezeichner_analysieren(speicher, semantik, name);

            if (symbol == NULL || symbol->art != SYM_DATENTYP || symbol->datentyp == NULL)
            {
                if (symbol == NULL && sem_lokalen_namen_melden(speicher, semantik, NULL, name, knoten->spanne))
                {
                    return semantik->typen.ungültig;
                }
                // Ein einzelner Großbuchstabe ist üblicherweise ein generischer Name, dem das `?` fehlt
                if (symbol == NULL && name.größe == 1 && name.daten[0] >= 'A' && name.daten[0] <= 'Z')
                {
                    char buf[256];
                    int n = snprintf(buf, sizeof(buf),
                        "Unbekannter Datentyp '%.*s'. Soll er generisch sein, steht '?%.*s' an der Stelle, die ihn "
                        "bestimmt.", (int)name.größe, name.daten, (int)name.größe, name.daten);
                    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne,
                        sem_text_kopieren(speicher, buf, n > 0 ? (g64)n : 0));
                    return semantik->typen.ungültig;
                }
                spf_diagnostik_melden_fehler_unbekannter_datentyp(
                    speicher, semantik->diagnostik, knoten->spanne, name);
                sem_korrektur_name(speicher, semantik, semantik->zone, name, true);
                return semantik->typen.ungültig;
            }

            sem_verweis(semantik, knoten->spanne, symbol);
            if (sem_alias_ist_offen(speicher, semantik, symbol, knoten->spanne))
            {
                return semantik->typen.ungültig;
            }

            BIS_feld_t targs = spezifizierung->bezeichner.typ_argumente;
            if (bis_feld_anzahl(targs) > 0)
            {
                if (!symbol->datentyp->ist_generisch_vorlage)
                {
                    spf_diagnostik_melden_fehler_generik(
                        speicher, semantik->diagnostik, knoten->spanne,
                        bis_text("Nicht-generischer Typ akzeptiert keine Typargumente."));
                    return semantik->typen.ungültig;
                }
                semantik->hinter_zeiger = hinter_zeiger;
                semantik->unter_zeiger = unter_zeiger;
                erg = sem_generik_typ_instanziieren(speicher, semantik, symbol, targs, knoten->spanne);
            }
            else if (symbol->datentyp->ist_generisch_vorlage)
            {
                semantik->hinter_zeiger = hinter_zeiger;
                semantik->unter_zeiger = unter_zeiger;
                erg = sem_generik_typ_instanziieren(speicher, semantik, symbol, targs, knoten->spanne);
            }
            else
            {
                erg = symbol->datentyp;
            }
            if (erg != NULL && erg->ist_undurchsichtig && !unter_zeiger)
            {
                spf_diagnostik_melden_fehler_fremd(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Ein undurchsichtiger Typ ('fremd typ') ist nur direkt hinter '*' erlaubt."));
                return semantik->typen.ungültig;
            }
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_DYN:
        {
            SEM_datentyp_t* vdt = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->dyn.vertrag_spez);
            if (!Datentyp_Gültig(vdt) || vdt->art != SPF_DATENTYP_ART_VERTRAG)
            {
                spf_diagnostik_melden_fehler_vertrag(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("dyn erfordert einen gültigen vertrag-Typ."));
                return semantik->typen.ungültig;
            }
            if (vdt->symbol != NULL && vdt->deklaration != NULL)
            {
                sem_vertrag_analysieren(speicher, semantik, vdt->symbol, vdt->deklaration);
            }
            if (!vdt->vertrag.ist_objektsicher)
            {
                spf_diagnostik_melden_fehler_vertrag(
                    speicher, semantik->diagnostik, knoten->spanne,
                    vdt->vertrag.objektsicher_grund.größe > 0
                        ? vdt->vertrag.objektsicher_grund
                        : bis_text("Vertrag ist nicht objektsicher für dyn."));
            }
            erg = sem_datentyp_dyn(speicher, vdt);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
        {
            // `Modul/Typ` bzw. `Modul/Typ[T; N]` (auch verschachtelt `A/B/Typ[T]`): Typ aus einem importierten Modul
            SYN_knoten_t* basis_spez = spezifizierung->assoziiert.basis_spez;
            if (!Spezifizierung_Gültig(spezifizierung->assoziiert.vertrag_spez))
            {
                SEM_symbol_t* modul = sem_spezifizierung_modul_suchen(semantik, semantik->zone, basis_spez, false);
                if (modul != NULL && modul->zone != NULL)
                {
                    sem_spezifizierung_modul_suchen(semantik, semantik->zone, basis_spez, true);
                    BIS_text_t name = spezifizierung->assoziiert.name;
                    SEM_symbol_t* typ = sem_modul_symbol(modul->zone, name);
                    if (typ == NULL && sem_lokalen_namen_melden(speicher, semantik, modul->zone, name, knoten->spanne))
                    {
                        return semantik->typen.ungültig;
                    }
                    if (typ == NULL || typ->art != SYM_DATENTYP || typ->datentyp == NULL)
                    {
                        spf_diagnostik_melden_fehler_unbekannter_datentyp(
                            speicher, semantik->diagnostik, knoten->spanne, name);
                        sem_korrektur_name(speicher, semantik, modul->zone, name, true);
                        return semantik->typen.ungültig;
                    }
                    sem_verweis(semantik, knoten->spanne, typ);
                    if (sem_alias_ist_offen(speicher, semantik, typ, knoten->spanne))
                    {
                        return semantik->typen.ungültig;
                    }

                    BIS_feld_t targs = spezifizierung->assoziiert.typ_argumente;
                    if (bis_feld_anzahl(targs) > 0)
                    {
                        if (!typ->datentyp->ist_generisch_vorlage)
                        {
                            spf_diagnostik_melden_fehler_generik(
                                speicher, semantik->diagnostik, knoten->spanne,
                                bis_text("Nicht-generischer Typ akzeptiert keine Typargumente."));
                            return semantik->typen.ungültig;
                        }
                        semantik->hinter_zeiger = hinter_zeiger;
                        semantik->unter_zeiger = unter_zeiger;
                        erg = sem_generik_typ_instanziieren(speicher, semantik, typ, targs, knoten->spanne);
                    }
                    else if (typ->datentyp->ist_generisch_vorlage)
                    {
                        semantik->hinter_zeiger = hinter_zeiger;
                        semantik->unter_zeiger = unter_zeiger;
                        erg = sem_generik_typ_instanziieren(speicher, semantik, typ, targs, knoten->spanne);
                    }
                    else
                    {
                        erg = typ->datentyp;
                    }
                    if (erg != NULL && erg->ist_undurchsichtig && !unter_zeiger)
                    {
                        spf_diagnostik_melden_fehler_fremd(
                            speicher, semantik->diagnostik, knoten->spanne,
                            bis_text("Ein undurchsichtiger Typ ('fremd typ') ist nur direkt hinter '*' erlaubt."));
                        return semantik->typen.ungültig;
                    }
                    break;
                }
            }

            SEM_datentyp_t* bdt = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->assoziiert.basis_spez);
            SEM_datentyp_t* vdt = Spezifizierung_Gültig(spezifizierung->assoziiert.vertrag_spez)
                ? sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->assoziiert.vertrag_spez)
                : NULL;
            if (!Datentyp_Gültig(bdt)) return semantik->typen.ungültig;

            if (bdt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
            {
                erg = sem_datentyp_generik_param(speicher, spezifizierung->assoziiert.name, -1);
                break;
            }

            SEM_datentyp_t* adt = sem_assoz_typ_suchen(semantik, bdt, vdt, spezifizierung->assoziiert.name);
            if (adt == NULL)
            {
                spf_diagnostik_melden_fehler_vertrag(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Assoziierter Typ wurde auf diesem Typ nicht gefunden."));
                return semantik->typen.ungültig;
            }
            if (bis_feld_anzahl(spezifizierung->assoziiert.typ_argumente) > 0)
            {
                if (!adt->ist_generisch_vorlage || adt->symbol == NULL)
                {
                    spf_diagnostik_melden_fehler_generik(
                        speicher, semantik->diagnostik, knoten->spanne,
                        bis_text("Nicht-generischer Typ akzeptiert keine Typargumente."));
                    return semantik->typen.ungültig;
                }
                semantik->hinter_zeiger = hinter_zeiger;
                semantik->unter_zeiger = unter_zeiger;
                erg = sem_generik_typ_instanziieren(
                    speicher, semantik, adt->symbol, spezifizierung->assoziiert.typ_argumente, knoten->spanne);
                break;
            }
            erg = adt;
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
        {
            SYN_spezifizierung_t* feld = spezifizierung;
            // Elemente einer Sicht und eines Feldes hinter '*' brauchen noch kein Layout
            semantik->hinter_zeiger = hinter_zeiger || !Ausdruck_Gültig(feld->feld.index);
            SEM_datentyp_t* basis_datentyp = sem_spezifizierung_analysieren(speicher, semantik, feld->feld.basis);
            SEM_datentyp_t* index_datentyp = NULL;
            g64 feste_anzahl = -1;

            if (Ausdruck_Gültig(feld->feld.index))
            {
                // `[N]T` braucht die Größe von T: ein noch offener Typ enthielte sich selbst
                if (!hinter_zeiger && basis_datentyp != NULL &&
                    basis_datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG &&
                    (basis_datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
                     basis_datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
                     basis_datentyp->art == SPF_DATENTYP_ART_VARIANTE))
                {
                    spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(speicher, semantik->diagnostik, knoten->spanne);
                    return semantik->typen.ungültig;
                }
                sem_ausdruck_analysieren(speicher, semantik, feld->feld.index, semantik->typen.g64);
                if (Datentyp_Gültig(feld->feld.index->datentyp))
                {
                    index_datentyp = feld->feld.index->datentyp;
                    if (!sem_datentyp_ist_ganzzahl(index_datentyp))
                    {
                        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                            speicher, semantik->diagnostik, feld->feld.index->spanne);
                    }
                }
                // Ohne feststehende Größe entstünde still eine Sicht oder ein leeres Feld (sss-8re)
                w32 ist_zahl = index_datentyp != NULL && sem_datentyp_ist_ganzzahl(index_datentyp);
                w32 steht_fest = sem_konstante_ganzzahl_auswerten(feld->feld.index, &feste_anzahl);
                if (ist_zahl && (!steht_fest || feste_anzahl < 0))
                {
                    spf_diagnostik_melden_fehler_speicher_sicherheit(
                        speicher, semantik->diagnostik, feld->feld.index->spanne,
                        bis_text(!steht_fest
                            ? "Die Feldgröße muss zur Übersetzungszeit feststehen: Zahlen, Konstanten "
                              "('N || …', auch mit '#!') und Rechnungen damit."
                            : "Die Feldgröße darf nicht negativ sein."));
                    return semantik->typen.ungültig;
                }
            }

            erg = sem_datentyp_feld(speicher, basis_datentyp, index_datentyp);
            if (erg != NULL && feste_anzahl >= 0)
            {
                erg->feld.anzahl = feste_anzahl;
                if (basis_datentyp != NULL)
                {
                    erg->ausrichtung = basis_datentyp->ausrichtung;
                    erg->größe = feste_anzahl * basis_datentyp->größe;
                }
                sem_umgebung_als_teil_prüfen(speicher, semantik, basis_datentyp, knoten->spanne);
                // Hinter '*' folgt die Größe, sobald das Element angelegt ist (sss-5jp)
                if (hinter_zeiger && semantik->layout_tiefe > 0 && basis_datentyp != NULL &&
                    !basis_datentyp->ist_abgeschlossen &&
                    (basis_datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
                     basis_datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
                     basis_datentyp->art == SPF_DATENTYP_ART_VARIANTE ||
                     basis_datentyp->art == SPF_DATENTYP_ART_FELD))
                {
                    erg->ist_abgeschlossen = false;
                    sem_layout_aufschieben(speicher, semantik, erg);
                }
            }
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
        {
            semantik->unter_zeiger = !spezifizierung->zeiger.ist_mehrfach;
            semantik->hinter_zeiger = true;
            SEM_datentyp_t* basis_datentyp =
                sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->zeiger.basis);
            erg = spezifizierung->zeiger.ist_mehrfach
                ? sem_datentyp_mehrfach_zeiger(speicher, basis_datentyp)
                : sem_datentyp_zeiger(speicher, basis_datentyp);
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            SEM_datentyp_t* rückgabe = semantik->typen.einheit;

            BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
            g32 anzahl_parameter = bis_feld_anzahl(spezifizierung->routine.parameter);
            for (g32 i = 0; i < anzahl_parameter; ++i)
            {
                SYN_knoten_t* param = bis_feld_zgr_element(spezifizierung->routine.parameter, i);
                semantik->hinter_zeiger = hinter_zeiger;
                SEM_datentyp_t* param_datentyp = sem_spezifizierung_analysieren(speicher, semantik, param);
                if (param_datentyp == NULL)
                {
                    param_datentyp = semantik->typen.ungültig;
                }
                bis_feld_zgr_hinzufügen(speicher, &parameter, &param_datentyp);
            }

            // `-> (A; B)`; die Namen darin beschreiben nur und gehören nicht zum Typ
            BIS_Feld(SEM_datentyp_t*) rückgaben = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
            g32 anzahl_rückgaben = bis_feld_anzahl(spezifizierung->routine.rückgaben);
            for (g32 i = 0; anzahl_rückgaben > 1 && i < anzahl_rückgaben; ++i)
            {
                SYN_rückgabe_eintrag_t* r = bis_feld_zgr_element(spezifizierung->routine.rückgaben, i);
                semantik->hinter_zeiger = hinter_zeiger;
                SEM_datentyp_t* dt = sem_spezifizierung_analysieren(speicher, semantik, r->spezifizierung);
                dt = dt != NULL ? dt : semantik->typen.ungültig;
                bis_feld_zgr_hinzufügen(speicher, &rückgaben, &dt);
                rückgabe = i == 0 ? dt : rückgabe;
            }
            if (Spezifizierung_Gültig(spezifizierung->routine.rückgabe))
            {
                semantik->hinter_zeiger = hinter_zeiger;
                rückgabe = sem_spezifizierung_analysieren(speicher, semantik, spezifizierung->routine.rückgabe);
                if (rückgabe != NULL)
                {
                    bis_feld_zgr_hinzufügen(speicher, &rückgaben, &rückgabe);
                }
            }

            erg = sem_datentyp_routine(speicher, parameter, rückgabe, NULL);
            if (erg != NULL)
            {
                sem_routine_rückgaben_setzen(speicher, erg, rückgaben);
            }
            if (erg != NULL && spezifizierung->routine.ist_fremd)
            {
                erg->routine.ist_c = true;
                SEM_c_signatur_t signatur = {.datentyp = erg, .spanne = knoten->spanne};
                bis_feld_zgr_hinzufügen(speicher, &semantik->c_signaturen, &signatur);
            }
        } break;

        default:
        {
            spf_diagnostik_melden_fehler_unbekannte_spezifizierung(
                speicher, semantik->diagnostik, knoten->spanne, knoten);
        } break;
    }

    return erg;
}

SEM_symbol_t*
sem_bezeichner_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t bezeichner)
{
    SEM_symbol_t* erg = spf_sem_zone_symbol_suchen(semantik->zone, bezeichner, true);
    // Ein Typ, der gerade über seinen Datentyp abgeschlossen wird, darf sich selbst nennen (`*Knoten`):
    // ihn erneut anzustoßen meldete einen Zyklus. Ob er sich als Wert enthält, prüft der Abschluss.
    w32 wird_abgeschlossen = erg != NULL && erg->art == SYM_DATENTYP && erg->datentyp != NULL &&
        erg->datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG;
    if (erg != NULL && erg->status == SYM_UNBEHANDELT && erg->knoten != NULL && !wird_abgeschlossen)
    {
        // On-Demand-Aufloesung fuer Vorwaertsreferenzen (Variablen, Schablonen, Optionen)
        if (erg->art == SYM_VARIABLE || erg->art == SYM_DATENTYP
            || (erg->art == SYM_KONSTANTE && erg->knoten->art == AST_KNOTEN_DEKLARATION_KONSTANTE))
        {
            SEM_zone_t* gesicherte_zone = semantik->zone;
            semantik->zone = semantik->global;
            sem_symbol_analysieren(speicher, semantik, erg, erg->knoten);
            semantik->zone = gesicherte_zone;
        }
    }
    return erg;
}

// Wie `sem_bezeichner_analysieren` für den Namen hinter '*': während eines Layouts wird eine
// noch offene 'schablone' oder 'variante' nur vorgemerkt (sss-2ul)
static SEM_symbol_t*
sem_zeigerziel_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t name)
{
    if (semantik->layout_tiefe > 0)
    {
        SEM_symbol_t* sym = spf_sem_zone_symbol_suchen(semantik->zone, name, true);
        if (sym != NULL && sym->art == SYM_DATENTYP && sym->status == SYM_UNBEHANDELT && sym->knoten != NULL &&
            sym->datentyp != NULL && !sym->datentyp->ist_generisch_vorlage &&
            (sym->datentyp->art == SPF_DATENTYP_ART_SCHABLONE || sym->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
             sym->datentyp->art == SPF_DATENTYP_ART_VARIANTE))
        {
            sem_layout_aufschieben(speicher, semantik, sym->datentyp);
            return sym;
        }
    }
    return sem_bezeichner_analysieren(speicher, semantik, name);
}

void
sem_datentypen_abschließen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl_symbole = bis_feld_anzahl(semantik->global->symbole);
    for (g32 i = 0; i < anzahl_symbole; ++i)
    {
        SEM_symbol_t* sym = bis_feld_zgr_element(semantik->global->symbole, i);
        if (sym->datentyp != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, sym, sym->datentyp, false);
        }
    }
}

void
sem_datentyp_abschließen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_symbol_t* symbol,
    SEM_datentyp_t* datentyp,
    w32 basis_eines_zeigers)
{
    if (datentyp == NULL)
    {
        return;
    }

    if (symbol != NULL && symbol->art == SYM_MODUL)
    {
        return;
    }

    if (datentyp->ist_abgeschlossen || datentyp->ist_generisch_vorlage)
    {
        return;
    }

    switch (datentyp->art)
    {
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            SEM_symbol_t* typ_sym = datentyp->symbol != NULL ? datentyp->symbol : symbol;
            sem_schablone_analysieren(speicher, semantik, typ_sym, datentyp->deklaration, basis_eines_zeigers);
        } break;

        case SPF_DATENTYP_ART_VARIANTE:
        {
            SEM_symbol_t* typ_sym = datentyp->symbol != NULL ? datentyp->symbol : symbol;
            // Hinter einem Zeiger darf eine `variante` auf sich selbst verweisen
            if (basis_eines_zeigers && datentyp->status == SPF_DATENTYP_STATUS_UNBEHANDELT && semantik->layout_tiefe > 0)
            {
                sem_layout_aufschieben(speicher, semantik, datentyp);
            }
            else if (!(basis_eines_zeigers && datentyp->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG))
            {
                sem_variante_analysieren(speicher, semantik, typ_sym, datentyp->deklaration);
            }
        } break;

        case SPF_DATENTYP_ART_FELD:
        {
            // Ein noch nicht vermessenes Feld hinter '*' wartet in `aufgeschoben`
            if (basis_eines_zeigers && datentyp->feld.anzahl >= 0)
            {
                break;
            }
            if (datentyp->feld.basis != NULL)
            {
                // Eine Sicht `[]T` verweist nur auf ihre Elemente
                sem_datentyp_abschließen(speicher, semantik, datentyp->feld.basis->symbol, datentyp->feld.basis,
                    datentyp->feld.anzahl < 0);
                if (datentyp->feld.anzahl >= 0)
                {
                    datentyp->ausrichtung = datentyp->feld.basis->ausrichtung;
                    datentyp->größe = datentyp->feld.anzahl * datentyp->feld.basis->größe;
                }
            }
            datentyp->ist_abgeschlossen = true;
        } break;

        case SPF_DATENTYP_ART_ZEIGER:
        {
            SEM_datentyp_t* basis = datentyp->zeiger.basis;
            if (basis != NULL)
            {
                sem_datentyp_abschließen(speicher, semantik, basis->symbol, basis, true);
            }
            datentyp->ist_abgeschlossen = true;
        } break;

        default:
            break;
    }
}

static w32
sem_ist_lwert(SYN_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return false;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return knoten->symbol != NULL && knoten->symbol->art == SYM_VARIABLE;
    }

    // Eine Teilsicht `b[a..c]` ist ein neuer Wert; beschreibbar sind erst ihre Elemente
    if (syn_ist_teilsicht(knoten))
    {
        return false;
    }

    // `Modul/Routine` und `Typ/Methode` sind Werte ohne Speicherstelle
    if (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT && knoten->symbol != NULL && knoten->symbol->art == SYM_ROUTINE)
    {
        return false;
    }

    // Eine Bahn wird mit dem ganzen Bündel zurückgeschrieben: `F()[0] = 1.` hätte kein Ziel
    if (knoten->art == AST_KNOTEN_AUSDRUCK_INDEX && knoten->ausdruck->index.basis != NULL &&
        knoten->ausdruck->index.basis->datentyp != NULL &&
        knoten->ausdruck->index.basis->datentyp->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        return sem_ist_lwert(knoten->ausdruck->index.basis);
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || knoten->art == AST_KNOTEN_AUSDRUCK_INDEX)
    {
        return true;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_UNÄR &&
        knoten->ausdruck != NULL &&
        knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
    {
        return true;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        return sem_ist_lwert(knoten->ausdruck->klammer.ausdruck);
    }

    return false;
}

// /länge und /daten eines Textes sind berechnete Werte ohne Speicherstelle
static w32
sem_ist_text_eigenschaft(SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || knoten->ausdruck == NULL)
    {
        return false;
    }
    SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
    SEM_datentyp_t* dt = basis != NULL ? basis->datentyp : NULL;
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = dt->zeiger.basis;
    }
    return dt != NULL && dt->art == SPF_DATENTYP_ART_TEXT;
}

static w32
sem_ist_adressierbar(SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (knoten == NULL) return false;
    if (sem_ist_lwert(knoten)) return true;
    if (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && knoten->symbol != NULL &&
        knoten->symbol->art == SYM_KONSTANTE &&
        !knoten->symbol->hat_konst_wert &&
        knoten->symbol->konst_ausdruck == NULL &&
        knoten->symbol != semantik->typen.symbol_wahr &&
        knoten->symbol != semantik->typen.symbol_unwahr &&
        knoten->symbol != semantik->typen.symbol_nichts)
    {
        return true;
    }
    if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        return sem_ist_adressierbar(semantik, knoten->ausdruck->klammer.ausdruck);
    }
    return false;
}

// Liegt die Stelle in einem unveränderlichen Wert? Unveränderlich sind Wertparameter, Konstanten und das Element
// einer »für«-Schleife samt allem, was direkt in ihnen liegt. Hinter Zeigern und Sichten darf immer geschrieben werden.
static w32
sem_ist_beliebig_feld(SYN_knoten_t* knoten)
{
    while (knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || knoten->ausdruck == NULL)
    {
        return false;
    }
    SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
    SEM_datentyp_t* dt = basis != NULL ? basis->datentyp : NULL;
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = dt->zeiger.basis;
    }
    return dt != NULL && sem_datentyp_ist_beliebig(dt);
}

static w32
sem_ist_unveränderlich(SYN_knoten_t* knoten)
{
    if (knoten == NULL) return false;

    if (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return knoten->symbol != NULL && knoten->symbol->art == SYM_KONSTANTE;
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_INDEX && knoten->ausdruck != NULL)
    {
        SYN_knoten_t* basis = knoten->ausdruck->index.basis;
        // Feste Felder [N]T liegen direkt im Besitzer; Sichten []T verweisen auf fremden Speicher
        return basis != NULL && basis->datentyp != NULL &&
            ((basis->datentyp->art == SPF_DATENTYP_ART_FELD && basis->datentyp->feld.anzahl >= 0) ||
             basis->datentyp->art == SPF_DATENTYP_ART_BÜNDEL) &&
            sem_ist_unveränderlich(basis);
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT && knoten->ausdruck != NULL)
    {
        SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
        if (basis == NULL || basis->datentyp == NULL)
        {
            return false;
        }
        SEM_datentyp_t* dt = basis->datentyp;
        SEM_datentyp_t* besitzer = dt->art == SPF_DATENTYP_ART_ZEIGER ? dt->zeiger.basis : dt;
        // Die Felder von `Beliebig` halten Wert und Typ zusammen; wer sie änderte, könnte den Typ fälschen
        if (besitzer != NULL && sem_datentyp_ist_beliebig(besitzer))
        {
            return true;
        }
        if (dt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            return basis->symbol != NULL && basis->symbol->zeigt_unveränderlich;
        }
        if ((dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl >= 0) || dt->art == SPF_DATENTYP_ART_TEXT)
        {
            return true; // /länge und /daten sind nicht beschreibbar
        }
        return sem_ist_unveränderlich(basis);
    }

    if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck != NULL)
    {
        return sem_ist_unveränderlich(knoten->ausdruck->klammer.ausdruck);
    }

    return false;
}

static SYN_knoten_t*
sem_routine_syntax_parameter(SYN_knoten_t* routine_dekl, BIS_feld_t* parameter)
{
    if (routine_dekl == NULL || routine_dekl->deklaration == NULL) return NULL;
    SYN_knoten_t* r_ausdr = routine_dekl->deklaration->routine.ausdruck;
    if (r_ausdr == NULL || r_ausdr->ausdruck == NULL) return NULL;
    *parameter = r_ausdr->ausdruck->routine.parameter;
    return r_ausdr;
}

// Fehlende Argumente [anzahl, bis) durch die Standardwerte ersetzen
static void
sem_standard_argumente_auffüllen(
    BIS_speicher_t* speicher,
    BIS_feld_t syn_params,
    BIS_Feld(SYN_knoten_t)* argumente,
    g32 bis,
    g32 param_versatz)
{
    g32 arg_anz = bis_feld_anzahl(*argumente);

    // Pruefen, ob alle fehlenden Parameter Standardwerte besitzen
    for (g32 i = arg_anz; i < bis; ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(syn_params, i + param_versatz);
        if (p == NULL || p->deklaration == NULL || !Ausdruck_Gültig(p->deklaration->initialisierung))
        {
            return;
        }
    }

    // Standardwerte als geklonte Argumente anfuegen (werden im Aufrufer-Scope ausgewertet!)
    for (g32 i = arg_anz; i < bis; ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(syn_params, i + param_versatz);
        SYN_knoten_t* klon = syn_knoten_klonen(speicher, p->deklaration->initialisierung);
        if (klon != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, argumente, klon);
        }
    }
}

// Argumentliste an die Parameter angleichen: Standardwerte ergänzen und überzählige Argumente
// für einen variadischen Parameter in einem Knoten bündeln. Mehrfaches Anwenden ist wirkungslos.
static void
sem_argumente_vorbereiten(
    BIS_speicher_t* speicher,
    SYN_knoten_t* routine_dekl,
    BIS_Feld(SYN_knoten_t)* argumente,
    SPF_spanne_t spanne,
    g32 param_versatz)
{
    BIS_feld_t syn_params;
    if (sem_routine_syntax_parameter(routine_dekl, &syn_params) == NULL) return;

    g32 erw_args = bis_feld_anzahl(syn_params) - param_versatz;
    g32 arg_anz = bis_feld_anzahl(*argumente);
    if (erw_args <= 0) return;

    if (syn_parameter_ist_c_variadisch(bis_feld_zgr_element(syn_params, erw_args - 1 + param_versatz)))
    {
        return; // C-variadisch: die variablen Argumente bleiben einzeln (sem_fremd_variadisch_analysieren)
    }
    if (!syn_parameter_ist_variadisch(bis_feld_zgr_element(syn_params, erw_args - 1 + param_versatz)))
    {
        if (arg_anz < erw_args)
        {
            sem_standard_argumente_auffüllen(speicher, syn_params, argumente, erw_args, param_versatz);
        }
        return;
    }

    g32 fest = erw_args - 1;
    if (arg_anz == erw_args)
    {
        SYN_knoten_t* letztes = bis_feld_zgr_element(*argumente, fest);
        if (letztes->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && letztes->ausdruck->variadisch.ist_gepackt)
        {
            letztes->ausdruck->variadisch.format = fest > 0 && sem_ist_format_signatur(syn_params)
                ? bis_feld_zgr_element(*argumente, fest - 1) : NULL;
            return;
        }
    }
    if (arg_anz < fest)
    {
        sem_standard_argumente_auffüllen(speicher, syn_params, argumente, fest, param_versatz);
        arg_anz = bis_feld_anzahl(*argumente);
        if (arg_anz < fest) return;
    }

    BIS_Feld(SYN_knoten_t) neu = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    for (g32 i = 0; i < fest; ++i)
    {
        bis_feld_zgr_hinzufügen(speicher, &neu, bis_feld_zgr_element(*argumente, i));
    }

    SYN_knoten_t* bündel = NULL;
    if (arg_anz == erw_args)
    {
        SYN_knoten_t* letztes = bis_feld_zgr_element(*argumente, fest);
        if (letztes->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && letztes->ausdruck->variadisch.ist_spreizung)
        {
            bündel = letztes;
        }
    }
    if (bündel == NULL)
    {
        BIS_Feld(SYN_knoten_t) elemente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        for (g32 i = fest; i < arg_anz; ++i)
        {
            bis_feld_zgr_hinzufügen(speicher, &elemente, bis_feld_zgr_element(*argumente, i));
        }
        if (arg_anz > fest)
        {
            SYN_knoten_t* erstes = bis_feld_zgr_element(*argumente, fest);
            SYN_knoten_t* letztes = bis_feld_zgr_element(*argumente, arg_anz - 1);
            spanne = spf_spanne_bereich(erstes->spanne, letztes->spanne);
        }
        bündel = syn_ausdruck_variadisch(speicher, spanne, elemente, false);
    }
    bündel->ausdruck->variadisch.ist_gepackt = true;
    bündel->ausdruck->variadisch.format = fest > 0 && sem_ist_format_signatur(syn_params)
        ? bis_feld_zgr_element(neu, fest - 1) : NULL;
    bis_feld_zgr_hinzufügen(speicher, &neu, bündel);
    *argumente = neu;
}

static BIS_text_t
sem_aufruf_name(SYN_knoten_t* basis)
{
    basis = sem_ohne_klammern(basis);
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        basis = basis->ausdruck->eigenschaft.eigenschaft;
    }
    return basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER
        ? basis->ausdruck->bezeichner.wert : bis_text("");
}

// Hat der Aufruf `knoten` nach `sem_argumente_vorbereiten` so viele Argumente wie die Routine Parameter? Meldet sonst,
// was sie erwartet. `parameter` zählt die Parameter samt der `versatz` ersten ohne Argument (1: `ego` hinter
// `x/M(…)`); `dekl` ist NULL beim Aufruf über einen Wert.
static w32
sem_argumentzahl_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SYN_knoten_t* dekl, g32 parameter, g32 versatz)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    BIS_feld_t argumente = a->aufruf.argumente;
    g32 gegeben = bis_feld_anzahl(argumente);
    g32 höchstens = parameter - versatz;
    g32 mindestens = höchstens;
    w32 beliebig_viele = false;

    BIS_feld_t syn_params;
    BIS_text_t fehlend = bis_text("");
    g32 anzahl_fehlend = 0;
    if (sem_routine_syntax_parameter(dekl, &syn_params) != NULL)
    {
        mindestens = 0;
        höchstens = 0;
        for (g32 i = versatz; i < bis_feld_anzahl(syn_params); ++i)
        {
            SYN_knoten_t* p = bis_feld_zgr_element(syn_params, i);
            if (syn_parameter_ist_c_variadisch(p) || syn_parameter_ist_variadisch(p))
            {
                beliebig_viele = true;
                continue;
            }
            höchstens += 1;
            if (p->deklaration == NULL || Ausdruck_Gültig(p->deklaration->initialisierung))
            {
                continue;
            }
            mindestens = höchstens;
            if (höchstens > gegeben && bis_feld_anzahl(p->deklaration->namen) > 0)
            {
                SYN_knoten_t* name = bis_feld_zgr_element(p->deklaration->namen, 0);
                fehlend = sem_texte_verbinden(speicher, fehlend, bis_text(anzahl_fehlend++ > 0 ? "«, »" : "»"));
                fehlend = sem_texte_verbinden(speicher, fehlend, SynAusdr_Text(name).wert);
            }
        }
    }
    if (gegeben >= mindestens && (beliebig_viele || gegeben <= höchstens))
    {
        return true;
    }

    SPF_spanne_t spanne = knoten->spanne;
    if (gegeben > höchstens)
    {
        SYN_knoten_t* erstes = bis_feld_zgr_element(argumente, höchstens);
        SYN_knoten_t* letztes = bis_feld_zgr_element(argumente, gegeben - 1);
        spanne = spf_spanne_bereich(erstes->spanne, letztes->spanne);
    }
    // Argumente für `?T | typ` und `?n | G32` sind schon herausgelöst, im Aufruf stehen sie aber
    if (a->aufruf.argumente_getrennt)
    {
        g32 erstellungszeit = bis_feld_anzahl(a->aufruf.erstellungszeit_argumente);
        gegeben += erstellungszeit;
        mindestens += erstellungszeit;
        höchstens += erstellungszeit;
    }

    char erwartet[64];
    if (beliebig_viele)
    {
        snprintf(erwartet, sizeof(erwartet), "mindestens %d Argument%s", (int)mindestens, mindestens == 1 ? "" : "e");
    }
    else if (mindestens < höchstens)
    {
        snprintf(erwartet, sizeof(erwartet), "%d bis %d Argumente", (int)mindestens, (int)höchstens);
    }
    else if (höchstens == 0)
    {
        snprintf(erwartet, sizeof(erwartet), "kein Argument");
    }
    else
    {
        snprintf(erwartet, sizeof(erwartet), "%d Argument%s", (int)höchstens, höchstens == 1 ? "" : "e");
    }
    char stehen[64];
    if (gegeben == 0)
    {
        snprintf(stehen, sizeof(stehen), "hier steht keines");
    }
    else
    {
        snprintf(stehen, sizeof(stehen), "hier %s %d", gegeben == 1 ? "steht" : "stehen", (int)gegeben);
    }

    BIS_text_t name = sem_aufruf_name(a->aufruf.basis);
    BIS_text_t text = bis_text("Die Routine");
    if (name.größe > 0)
    {
        text = sem_texte_verbinden(speicher, sem_texte_verbinden(speicher, bis_text("»"), name), bis_text("«"));
    }
    char zahlen[160];
    snprintf(zahlen, sizeof(zahlen), " erwartet %s, %s.", erwartet, stehen);
    text = sem_texte_verbinden(speicher, text, bis_text(zahlen));
    if (anzahl_fehlend > 0)
    {
        text = sem_texte_verbinden(speicher, text, bis_text(anzahl_fehlend == 1 ? " Es fehlt " : " Es fehlen "));
        text = sem_texte_verbinden(speicher, sem_texte_verbinden(speicher, text, fehlend), bis_text("«."));
    }
    spf_diagnostik_melden_fehler_argumentzahl(speicher, semantik->diagnostik, spanne, text);
    return false;
}

// Prüft das gebündelte Argument eines variadischen Parameters vom Typ `[]T`
static void
sem_variadisch_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* folge_dt)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    g32 anzahl = bis_feld_anzahl(ausdruck->variadisch.elemente);
    w32 passt_zum_parameter = ausdruck->variadisch.ist_gepackt && folge_dt != NULL &&
        folge_dt->art == SPF_DATENTYP_ART_FELD && folge_dt->feld.basis != NULL;

    if (!passt_zum_parameter)
    {
        if (!ausdruck->variadisch.ist_gepackt)
        {
            spf_diagnostik_melden_fehler_variadisch(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("'..folge' ist nur als einziges Argument für einen variadischen Parameter erlaubt."));
        }
        for (g32 i = 0; i < anzahl; ++i)
        {
            sem_ausdruck_analysieren(speicher, semantik, bis_feld_zgr_element(ausdruck->variadisch.elemente, i), NULL);
        }
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    knoten->datentyp = folge_dt;
    SEM_datentyp_t* element_dt = folge_dt->feld.basis;
    w32 ist_dyn = sem_datentyp_ist_dyn_zeiger(element_dt);

    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* element = bis_feld_zgr_element(ausdruck->variadisch.elemente, i);
        SEM_datentyp_t* ziel = ausdruck->variadisch.ist_spreizung ? folge_dt : element_dt;
        // Eine Closure liegt schon im Rahmen des Aufrufers: ihr Zeiger genügt
        w32 ist_closure = ist_dyn && sem_ist_lambda(element) != NULL;
        w32 verpacken = ist_dyn && !ausdruck->variadisch.ist_spreizung && !ist_closure;
        if (ist_closure)
        {
            sem_closure_binden(element);
        }

        sem_ausdruck_analysieren(speicher, semantik, element, verpacken ? NULL : ziel);
        if (!Datentyp_Gültig(ziel) || !Datentyp_Gültig(element->datentyp))
        {
            continue;
        }

        if (verpacken && element->datentyp->art != SPF_DATENTYP_ART_ZEIGER)
        {
            // Werte werden beim Aufruf kopiert und automatisch zu `*dyn Vertrag` verpackt
            SEM_datentyp_t* wert_dt = sem_typ_konkretisieren(semantik, element->datentyp);
            if (wert_dt != element->datentyp)
            {
                sem_ausdruck_analysieren(speicher, semantik, element, wert_dt);
            }
            SEM_datentyp_t* vertrag = element_dt->zeiger.basis->dyn.vertrag;
            if (vertrag == NULL || !vertrag->vertrag.ist_objektsicher ||
                !sem_typ_implementiert_vertrag(semantik, wert_dt, vertrag))
            {
                spf_diagnostik_melden_fehler_variadisch(
                    speicher, semantik->diagnostik, element->spanne,
                    bis_text("Der Typ dieses Arguments erfüllt den Vertrag des variadischen Parameters nicht."));
            }
        }
        else if (ziel->art == SPF_DATENTYP_ART_ZEIGER && ziel->zeiger.basis != NULL &&
                 ziel->zeiger.basis->art != SPF_DATENTYP_ART_EINHEIT &&
                 element->symbol == semantik->typen.symbol_nichts)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, element->spanne,
                bis_text("nichts darf keinem Non-Null-Zeigerparameter übergeben werden."));
        }
        else if (!sem_wert_passt(speicher, semantik, ziel, element))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, element->spanne, ziel, element->datentyp);
        }
    }

    if (ausdruck->variadisch.format != NULL)
    {
        sem_format_prüfen(speicher, semantik, knoten);
    }
}

static SEM_datentyp_t*
sem_binär_ergebnis_typ(SEM_t* semantik, SEM_datentyp_t* links, SEM_datentyp_t* rechts)
{
    if (links == NULL || rechts == NULL)
    {
        return semantik->typen.ungültig;
    }

    if (links->art == SPF_DATENTYP_ART_UNGÜLTIG || rechts->art == SPF_DATENTYP_ART_UNGÜLTIG)
    {
        return semantik->typen.ungültig;
    }

    w32 links_untyp = (links->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;
    w32 rechts_untyp = (rechts->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;

    if (links->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL || rechts->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
    {
        if (links->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && rechts->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
        {
            if (links_untyp && !rechts_untyp)
            {
                return rechts;
            }
            if (rechts_untyp && !links_untyp)
            {
                return links;
            }
            return links->größe >= rechts->größe ? links : rechts;
        }
        return links->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ? links : rechts;
    }

    if (links_untyp && !rechts_untyp)
    {
        return rechts;
    }
    if (rechts_untyp && !links_untyp)
    {
        return links;
    }

    return links->größe >= rechts->größe ? links : rechts;
}

#include "spf/semantik_einbettung.c"
#include "spf/semantik_erbe.c"
#include "spf/semantik_überladung.c"
#include "spf/semantik_mit.c"
#include "spf/semantik_fremd.c"
#include "spf/semantik_selbst.c"
#include "spf/semantik_werkbank.c"
#include "spf/semantik_format.c"

static void
sem_einbettung_prüfen_vorab(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, SPF_spanne_t spanne)
{
    sem_einbettung_prüfen(speicher, semantik, datentyp, spanne);
}

#include "spf/semantik_import.c"

/* ausdruck analysieren {{{ */
static w32
sem_ist_nutzdaten_variante(SEM_datentyp_t* dt)
{
    return dt != NULL && dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.hat_payload;
}

// Schablonen, Felder, Sichten, Code und '*dyn' liegen im Speicher: ihre Operanden sind nur Adressen
static w32
sem_ist_aggregat_ohne_vergleich(SEM_datentyp_t* dt)
{
    return dt != NULL && (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
                          dt->art == SPF_DATENTYP_ART_FELD || dt->art == SPF_DATENTYP_ART_CODE ||
                          dt->art == SPF_DATENTYP_ART_DYN || sem_datentyp_ist_dyn_zeiger(dt));
}

// Ohne 'impl' von 'Gleich'/'Ordnung' (das schon behandelt ist) lassen sich Aggregate nicht vergleichen
static void
sem_aggregat_vergleich_melden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SEM_datentyp_t* dt = knoten->ausdruck->binär.links->datentyp;
    if (!sem_ist_aggregat_ohne_vergleich(dt))
    {
        dt = knoten->ausdruck->binär.rechts->datentyp;
    }
    w32 gleichheit = knoten->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_GLEICH
        || knoten->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_UNGLEICH;

    const char* text;
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE)
    {
        text = gleichheit
            ? "Schablonen lassen sich nur vergleichen, wenn sie 'Gleich' implementieren."
            : "Schablonen lassen sich nur ordnen, wenn sie 'Ordnung' implementieren.";
    }
    else if (dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        text = gleichheit
            ? "Vereinigungen lassen sich nur vergleichen, wenn sie 'Gleich' implementieren."
            : "Vereinigungen lassen sich nur ordnen, wenn sie 'Ordnung' implementieren.";
    }
    else if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        text = "Felder und Sichten lassen sich nicht als Ganzes vergleichen; die Elemente einzeln vergleichen.";
    }
    else if (dt->art == SPF_DATENTYP_ART_CODE)
    {
        text = "Code lässt sich nicht vergleichen.";
    }
    else
    {
        text = "'*dyn'-Werte lassen sich nicht vergleichen.";
    }
    spf_diagnostik_melden_fehler_vertrag(speicher, semantik->diagnostik, knoten->spanne, bis_text((char*)text));
}

// `/Name` oder `Typ/Name` eines Eintrags ohne Nutzdaten: sein Wert ist allein die Marke
static w32
sem_ist_eintrag_ohne_nutzdaten(SYN_knoten_t* knoten, g64* marke)
{
    while (knoten != NULL && knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }
    if (knoten == NULL || !sem_ist_nutzdaten_variante(knoten->datentyp))
    {
        return false;
    }

    SEM_datentyp_t* dt = knoten->datentyp;
    g32 index = -1;
    if (knoten->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
    {
        index = knoten->ausdruck->variante_kurz.aufgelöster_index;
    }
    else if (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
        SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;
        if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP && eig != NULL)
        {
            index = sem_datentyp_variante_suchen(dt, SynAusdr_Text(eig).wert);
        }
    }
    if (index < 0 || index >= bis_feld_anzahl(dt->variante.einträge))
    {
        return false;
    }

    SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(dt->variante.einträge, index);
    *marke = eintrag->tag;
    return eintrag->art == SYN_VARIANTE_EINTRAG_EINHEIT;
}

// Ohne 'Gleich'/'Ordnung' gibt es für Varianten mit Nutzdaten keinen Wertvergleich, nur den der Marke
static void
sem_variante_vergleich_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (knoten->ausdruck->binär.op != AST_AUSDRUCK_BINÄR_GLEICH && knoten->ausdruck->binär.op != AST_AUSDRUCK_BINÄR_UNGLEICH)
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Varianten mit Nutzdaten lassen sich nur ordnen, wenn sie 'Ordnung' implementieren."));
        return;
    }

    g64 marke = 0;
    w32 links_fest = sem_ist_eintrag_ohne_nutzdaten(knoten->ausdruck->binär.links, &marke);
    if (!links_fest && !sem_ist_eintrag_ohne_nutzdaten(knoten->ausdruck->binär.rechts, &marke))
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Varianten mit Nutzdaten lassen sich ohne 'Gleich' nur mit einem Eintrag ohne Nutzdaten "
                     "vergleichen (x == /Name); für Werte 'Gleich' implementieren oder 'weiche' verwenden."));
        return;
    }
    knoten->ausdruck->binär.marke_vergleichen = true;
    knoten->ausdruck->binär.marke_links_fest = links_fest;
    knoten->ausdruck->binär.marke_wert = marke;
}

// Ein Ganzzahlliteral muss in seinen Typ passen (breiter als 64 Bit wird nicht gerechnet)
static void
sem_literal_bereich_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SEM_datentyp_t* dt = knoten->datentyp;
    knoten->ausdruck->ganzzahl.normiert = knoten->ausdruck->ganzzahl.wert;
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_GANZE_ZAHL ||
        (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0 || dt->größe <= 0)
    {
        return;
    }

    n64 oben = (n64)knoten->ausdruck->ganzzahl.hoch;
    if (dt->größe > 8)
    {
        // G128: dezimale Beträge höchstens 2^127 - 1 (negiert 2^127)
        w32 bitfolge = knoten->ausdruck->ganzzahl.bitmuster && !knoten->ausdruck->ganzzahl.negiert;
        if (!sem_datentyp_ist_vorzeichenlos(dt) && !bitfolge && oben > (n64)INT64_MAX &&
            !(knoten->ausdruck->ganzzahl.negiert && knoten->ausdruck->ganzzahl.wert == 0 && oben == (n64)INT64_MAX + 1))
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Die Zahl passt nicht in den Zieltyp."));
        }
        return;
    }

    g64 bits = dt->größe >= 8 ? 64 : dt->größe * 8;
    n64 grenze = bits == 64 ? UINT64_MAX : (1ULL << bits) - 1;
    // Hex-, Binär- und andere Bitmuster dürfen auch das Vorzeichenbit setzen
    w32 muster = knoten->ausdruck->ganzzahl.bitmuster && !knoten->ausdruck->ganzzahl.negiert;
    n64 wert = (n64)knoten->ausdruck->ganzzahl.wert;
    if (muster && !sem_datentyp_ist_vorzeichenlos(dt) && wert <= grenze && bits < 64 && (wert >> (bits - 1)) != 0)
    {
        knoten->ausdruck->ganzzahl.normiert = (g64)(wert | ~grenze);
    }
    if (!sem_datentyp_ist_vorzeichenlos(dt) && !muster)
    {
        grenze = (grenze >> 1) + (knoten->ausdruck->ganzzahl.negiert ? 1 : 0);
    }
    if (oben != 0 || (n64)knoten->ausdruck->ganzzahl.wert > grenze)
    {
        spf_diagnostik_melden_fehler_speicher_sicherheit(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Die Zahl passt nicht in den Zieltyp."));
    }
}

static w32
sem_ist_feste_zahl(SEM_datentyp_t* dt)
{
    return Datentyp_Gültig(dt) && (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) == 0 &&
        (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL || dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL);
}

// Ganzzahl ohne eigenen Typ: Literal, Konstante oder eine Rechnung nur aus solchen
static w32
sem_ist_offene_ganzzahl(SEM_datentyp_t* dt)
{
    return Datentyp_Gültig(dt) && (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0 &&
        dt->art == SPF_DATENTYP_ART_GANZE_ZAHL;
}

// Dezimalzahl ohne eigenen Typ: Kommaliteral, Konstante oder Ausdruck mit offenem Kommaliteral
static w32
sem_ist_offene_dezimalzahl(SEM_datentyp_t* dt)
{
    return Datentyp_Gültig(dt) && (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0 &&
        dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL;
}

// Passt der Wert einer Konstante? Ohne 'streng' darf er wie ein Literal die Bits eines
// vorzeichenlosen Ziels negativ angeben (-11 an N32)
static w32
sem_konstante_passt(g64 wert, w32 quelle_vorzeichenlos, SEM_datentyp_t* ziel, w32 streng)
{
    if (ziel->art != SPF_DATENTYP_ART_GANZE_ZAHL || ziel->größe <= 0)
    {
        return true;
    }
    w32 ziel_vorzeichenlos = sem_datentyp_ist_vorzeichenlos(ziel);
    w32 negativ = !quelle_vorzeichenlos && wert < 0;
    if (negativ && ziel_vorzeichenlos && streng)
    {
        return false;
    }
    if (ziel->größe >= 8)
    {
        return ziel_vorzeichenlos || !quelle_vorzeichenlos || wert >= 0;
    }
    g64 bits = ziel->größe * 8;
    if (negativ)
    {
        return wert >= -((g64)1 << (bits - 1));
    }
    n64 grenze = ((n64)1 << (ziel_vorzeichenlos ? bits : bits - 1)) - 1;
    return (n64)wert <= grenze;
}

// Gibt einer untypisierten Zahl den Typ, in dem gerechnet wird (mit Bereichsprüfung)
static void
sem_untypisiert_umtypen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* ziel, w32 streng)
{
    if (knoten == NULL || knoten->ausdruck == NULL || ziel == NULL)
    {
        return;
    }
    w32 offen_ganz = sem_ist_offene_ganzzahl(knoten->datentyp);
    w32 offen_dez = sem_ist_offene_dezimalzahl(knoten->datentyp);
    if (!offen_ganz && !(offen_dez && ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL))
    {
        return;
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            knoten->datentyp = ziel;
            sem_literal_bereich_prüfen(speicher, semantik, knoten);
            knoten->wert = bis_wert_g64(speicher, knoten->ausdruck->ganzzahl.normiert);
        } return;

        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            knoten->datentyp = ziel;
        } return;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            if (knoten->symbol == NULL)
            {
                return;
            }
            if (offen_dez)
            {
                if (knoten->symbol->konst_ausdruck == NULL)
                {
                    return;
                }
                break;
            }
            if (!knoten->symbol->hat_konst_wert)
            {
                return;
            }
            if (!sem_konstante_passt(knoten->symbol->konst_ganz_wert,
                    sem_datentyp_ist_vorzeichenlos(knoten->datentyp), ziel, streng))
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Die Zahl passt nicht in den Zieltyp."));
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            sem_untypisiert_umtypen(speicher, semantik, knoten->ausdruck->klammer.ausdruck, ziel, streng);
        } break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            SYN_knoten_t* schritt = knoten->ausdruck->aufruf.rechenschritt;
            if (schritt == NULL)
            {
                return;
            }
            sem_untypisiert_umtypen(speicher, semantik, schritt, ziel, streng);
            knoten->datentyp = schritt->datentyp;
        } return;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            SYN_knoten_t* operand = knoten->ausdruck->unär.ausdruck;
            sem_untypisiert_umtypen(speicher, semantik, operand, ziel, streng);
            g64 wert = 0;
            if (knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_MINUS &&
                ziel->art == SPF_DATENTYP_ART_GANZE_ZAHL && sem_datentyp_ist_vorzeichenlos(ziel) &&
                sem_konstante_ganzzahl_auswerten(operand, &wert) && wert != 0)
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Die Zahl passt nicht in den Zieltyp."));
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            g32 bop = knoten->ausdruck->binär.op;
            if (ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL &&
                (bop == AST_AUSDRUCK_BINÄR_MODULO ||
                 (bop >= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && bop <= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS) ||
                 (bop >= AST_AUSDRUCK_BINÄR_ADD_UMBRUCH && bop <= AST_AUSDRUCK_BINÄR_MUL_UMBRUCH)))
            {
                return;
            }
            sem_untypisiert_umtypen(speicher, semantik, knoten->ausdruck->binär.links, ziel, streng);
            sem_untypisiert_umtypen(speicher, semantik, knoten->ausdruck->binär.rechts, ziel, streng);
        } break;

        default: return;
    }
    knoten->datentyp = ziel;
}

// Ganzzahl, die von sich aus keinen Typ hat, auch wenn sie inzwischen den eines Gegenübers trägt. Mit `aus_weite` nur
// Ausdrücke, die ihn ersatzweise von der Weite in `Bit/SchiebeLinks(1; n)` haben
static w32
sem_ist_zahl_ohne_eigenen_typ(const SYN_knoten_t* knoten, w32 aus_weite)
{
    knoten = syn_rechenschritt((SYN_knoten_t*)knoten);
    if (knoten == NULL || knoten->ausdruck == NULL || !Datentyp_Gültig(knoten->datentyp) ||
        knoten->datentyp->art != SPF_DATENTYP_ART_GANZE_ZAHL)
    {
        return false;
    }
    const SYN_ausdruck_t* a = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL: return !aus_weite;
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            return !aus_weite && knoten->symbol != NULL && knoten->symbol->hat_konst_wert &&
                sem_ist_offene_ganzzahl(knoten->symbol->datentyp);
        case AST_KNOTEN_AUSDRUCK_KLAMMER: return sem_ist_zahl_ohne_eigenen_typ(a->klammer.ausdruck, aus_weite);
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            return a->unär.op == AST_AUSDRUCK_UNÄR_MINUS && sem_ist_zahl_ohne_eigenen_typ(a->unär.ausdruck, aus_weite);
        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            const SYN_knoten_t* links = a->binär.links;
            const SYN_knoten_t* rechts = a->binär.rechts;
            if (a->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS || a->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS)
            {
                return a->binär.weite_gibt_typ || sem_ist_zahl_ohne_eigenen_typ(links, true) ||
                    (!aus_weite && sem_ist_zahl_ohne_eigenen_typ(links, false) &&
                        sem_ist_zahl_ohne_eigenen_typ(rechts, false));
            }
            return a->binär.operator_methode == NULL &&
                sem_ist_zahl_ohne_eigenen_typ(links, false) && sem_ist_zahl_ohne_eigenen_typ(rechts, false) &&
                (!aus_weite || sem_ist_zahl_ohne_eigenen_typ(links, true) || sem_ist_zahl_ohne_eigenen_typ(rechts, true));
        }
        default: return false;
    }
}

// Rechnet in einem Ausdruck, der seinen Typ nur von der Weite hat, mit dem breiteren `ziel`
static void
sem_zahl_wieder_öffnen(SEM_t* semantik, SYN_knoten_t* knoten)
{
    knoten->datentyp = semantik->typen.literal_ganzzahl;
    knoten = syn_rechenschritt(knoten);
    SYN_ausdruck_t* a = knoten->ausdruck;
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_KLAMMER: sem_zahl_wieder_öffnen(semantik, a->klammer.ausdruck); break;
        case AST_KNOTEN_AUSDRUCK_UNÄR: sem_zahl_wieder_öffnen(semantik, a->unär.ausdruck); break;
        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            sem_zahl_wieder_öffnen(semantik, a->binär.links);
            if (a->binär.op != AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && a->binär.op != AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS)
            {
                sem_zahl_wieder_öffnen(semantik, a->binär.rechts);
            }
        } break;
        default: break;
    }
    knoten->datentyp = semantik->typen.literal_ganzzahl;
}

static void
sem_weite_verbreitern(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* ziel)
{
    if (ziel != NULL && ziel->art == SPF_DATENTYP_ART_GANZE_ZAHL && sem_ist_feste_zahl(ziel) &&
        Datentyp_Gültig(knoten->datentyp) && ziel->größe > knoten->datentyp->größe &&
        sem_ist_zahl_ohne_eigenen_typ(knoten, true))
    {
        sem_zahl_wieder_öffnen(semantik, knoten);
        sem_untypisiert_umtypen(speicher, semantik, knoten, ziel, true);
    }
}

#define SEM_BITS_MAX 128 // der breiteste Ganzzahltyp

// Wie viele Bits das Ergebnis eines Schiebens aus lauter Konstanten braucht
typedef struct SEM_schiebebedarf_t
{
    g32 bits; // des Betrags
    g32 weite;
    w32 negativ;
    w32 zweierpotenz; // -2^31 passt in G32, 2^31 nicht
} SEM_schiebebedarf_t;

// Der Betrag einer Zahl ohne festen Typ. Ist er nicht zu ermitteln, gilt das Meiste, was in ihren Typ passt
static sss_u128
sem_offene_zahl_betrag(SYN_knoten_t* knoten, w32* negativ)
{
    SYN_knoten_t* k = syn_rechenschritt(knoten);
    SYN_ausdruck_t* a = k->ausdruck;
    g64 wert = 0;
    if (k->art == AST_KNOTEN_AUSDRUCK_GANZZAHL)
    {
        return sss_128_neu((n64)a->ganzzahl.wert, (n64)a->ganzzahl.hoch);
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        return sem_offene_zahl_betrag(a->klammer.ausdruck, negativ);
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_UNÄR && a->unär.op == AST_AUSDRUCK_UNÄR_MINUS)
    {
        sss_u128 betrag = sem_offene_zahl_betrag(a->unär.ausdruck, negativ);
        *negativ = !*negativ;
        return betrag;
    }
    w32 vorzeichenlos = sem_datentyp_ist_vorzeichenlos(k->datentyp);
    if (sem_konstante_ganzzahl_auswerten(k, &wert))
    {
        *negativ = wert < 0 && !vorzeichenlos;
        return sss_128_neu(*negativ ? 0 - (n64)wert : (n64)wert, 0);
    }
    *negativ = !vorzeichenlos;
    return sss_128_rechts(sss_128_neu(UINT64_MAX, UINT64_MAX),
        (unsigned)(SEM_BITS_MAX - k->datentyp->größe * 8 + (vorzeichenlos ? 0 : 1)), false);
}

// `unwahr`, wenn nicht beide Seiten feststehen
static w32
sem_schiebebedarf(SYN_knoten_t* knoten, SEM_schiebebedarf_t* erg)
{
    SYN_knoten_t* links = knoten->ausdruck->binär.links;
    g64 weite = 0;
    if (!sem_ist_zahl_ohne_eigenen_typ(links, false) || !sem_konstante_ganzzahl_auswerten(knoten->ausdruck->binär.rechts, &weite))
    {
        return false;
    }
    w32 negativ = false;
    sss_u128 betrag = sem_offene_zahl_betrag(links, &negativ);
    sss_u128 ohne_unterstes = sss_128_sub(betrag, sss_128_neu(1, 0));
    *erg = (SEM_schiebebedarf_t){
        .weite = weite >= 0 && weite < SEM_BITS_MAX ? (g32)weite : SEM_BITS_MAX,
        .negativ = negativ && !sss_128_null(betrag),
        .zweierpotenz = (betrag.lo & ohne_unterstes.lo) == 0 && (betrag.hi & ohne_unterstes.hi) == 0,
    };
    for (; !sss_128_null(betrag); betrag = sss_128_rechts(betrag, 1, false))
    {
        erg->bits += 1;
    }
    if (knoten->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && erg->bits > 0)
    {
        erg->bits += erg->weite;
    }
    return true;
}

static w32
sem_schiebebedarf_passt(SEM_schiebebedarf_t bedarf, SEM_datentyp_t* typ)
{
    g32 bits = (g32)typ->größe * 8;
    if (bedarf.weite >= bits)
    {
        return false;
    }
    if (sem_datentyp_ist_vorzeichenlos(typ))
    {
        return !bedarf.negativ && bedarf.bits <= bits;
    }
    return bedarf.bits < bits || (bedarf.bits == bits && bedarf.negativ && bedarf.zweierpotenz);
}

// Der erste Typ, in dem beim Schieben nichts verloren geht. Passt es in keinen, wird das gemeldet: NULL
static SEM_datentyp_t*
sem_schiebetyp_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_schiebebedarf_t bedarf,
    SEM_datentyp_t* const* typen, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (sem_schiebebedarf_passt(bedarf, typen[i]))
        {
            return typen[i];
        }
    }
    spf_diagnostik_melden_fehler_speicher_sicherheit(speicher, semantik->diagnostik, knoten->spanne,
        bis_text(bedarf.weite >= SEM_BITS_MAX
            ? "Die Weite beim Schieben einer Zahl ohne Typ liegt zwischen 0 und 127."
            : "Das Ergebnis passt in keinen Ganzzahltyp. Sollen Bits wegfallen, braucht die Zahl einen Typ: N64(1)."));
    return NULL;
}

// Untypisierte Operanden rechnen im Typ des Gegenübers; sind beide offen, im erwarteten Typ
static void
sem_operanden_umtypen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet)
{
    g32 op = knoten->ausdruck->binär.op;
    SYN_knoten_t* links = knoten->ausdruck->binär.links;
    SYN_knoten_t* rechts = knoten->ausdruck->binär.rechts;
    if (!Datentyp_Gültig(links->datentyp) || !Datentyp_Gültig(rechts->datentyp))
    {
        return;
    }

    w32 schieben = op >= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS && op <= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS;
    w32 vergleich = op >= AST_AUSDRUCK_BINÄR_GLEICH && op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH;
    w32 nur_ganzzahl = schieben || op == AST_AUSDRUCK_BINÄR_MODULO ||
        (op >= AST_AUSDRUCK_BINÄR_ADD_UMBRUCH && op <= AST_AUSDRUCK_BINÄR_MUL_UMBRUCH);

    SEM_datentyp_t* ziel = !vergleich && sem_ist_feste_zahl(erwartet) &&
        (!nur_ganzzahl || erwartet->art == SPF_DATENTYP_ART_GANZE_ZAHL) ? erwartet : NULL;

    knoten->ausdruck->binär.weite_gibt_typ = false;
    if (schieben)
    {
        sem_weite_verbreitern(speicher, semantik, links, ziel);
        // Die Verschiebeweite bestimmt den Typ des linken Werts nur, wenn er sonst keinen hat
        if (sem_ist_offene_ganzzahl(links->datentyp))
        {
            SEM_datentyp_t* weite = sem_ist_feste_zahl(rechts->datentyp) ? rechts->datentyp : NULL;
            SEM_schiebebedarf_t bedarf = {0};
            SEM_basis_typen_t* t = &semantik->typen;
            if (ziel != NULL && (weite == NULL || sem_datentypen_kompatibel(ziel, weite, false) ||
                    sem_datentypen_kompatibel(weite, ziel, false)))
            {
                sem_untypisiert_umtypen(speicher, semantik, links, ziel, true);
            }
            else if (weite != NULL)
            {
                SEM_datentyp_t* typ = weite->größe >= 4 ? weite : t->g32;
                w32 vorzeichenlos = sem_datentyp_ist_vorzeichenlos(typ);
                if (sem_schiebebedarf(knoten, &bedarf) && !(bedarf.negativ && vorzeichenlos))
                {
                    SEM_datentyp_t* typen[] = { typ, vorzeichenlos ? t->n64 : t->g64, vorzeichenlos ? t->n128 : t->g128 };
                    SEM_datentyp_t* breit = sem_schiebetyp_wählen(
                        speicher, semantik, knoten, bedarf, typen, (g32)(sizeof(typen) / sizeof(typen[0])));
                    typ = breit != NULL ? breit : typ;
                }
                sem_untypisiert_umtypen(speicher, semantik, links, typ, true);
                knoten->ausdruck->binär.weite_gibt_typ = true;
            }
            else if (sem_schiebebedarf(knoten, &bedarf))
            {
                // Wie ein Literal: G32, und nur wenn das Ergebnis nicht passt, der nächste Typ
                SEM_datentyp_t* typen[] = { links->datentyp, t->literal_g64, t->literal_n64, t->literal_g128, t->literal_n128 };
                SEM_datentyp_t* breit = sem_schiebetyp_wählen(
                    speicher, semantik, knoten, bedarf, typen, (g32)(sizeof(typen) / sizeof(typen[0])));
                sem_untypisiert_umtypen(speicher, semantik, links, breit, true);
            }
        }
        if (sem_ist_feste_zahl(links->datentyp))
        {
            sem_untypisiert_umtypen(speicher, semantik, rechts, links->datentyp, true);
        }
        return;
    }

    // `Bit/SchiebeLinks(1; n) == g64`: Die Weite gibt der 1 nur dann einen Typ, wenn es sonst keiner tut
    if (ziel != NULL && sem_ist_zahl_ohne_eigenen_typ(links, false) && sem_ist_zahl_ohne_eigenen_typ(rechts, false))
    {
        sem_weite_verbreitern(speicher, semantik, links, ziel);
        sem_weite_verbreitern(speicher, semantik, rechts, ziel);
    }
    sem_weite_verbreitern(speicher, semantik, links, rechts->datentyp);
    sem_weite_verbreitern(speicher, semantik, rechts, links->datentyp);

    if (sem_ist_feste_zahl(rechts->datentyp))
    {
        if (rechts->datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL &&
            sem_ist_offene_dezimalzahl(links->datentyp))
        {
            if (ziel != NULL && ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
            {
                sem_untypisiert_umtypen(speicher, semantik, links, ziel, true);
            }
        }
        else
        {
            sem_untypisiert_umtypen(speicher, semantik, links, rechts->datentyp, true);
        }
    }
    else if (sem_ist_feste_zahl(links->datentyp))
    {
        if (links->datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL &&
            sem_ist_offene_dezimalzahl(rechts->datentyp))
        {
            if (ziel != NULL && ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
            {
                sem_untypisiert_umtypen(speicher, semantik, rechts, ziel, true);
            }
        }
        else
        {
            sem_untypisiert_umtypen(speicher, semantik, rechts, links->datentyp, true);
        }
    }
    else if (ziel != NULL &&
             (sem_ist_offene_ganzzahl(links->datentyp) ||
              (sem_ist_offene_dezimalzahl(links->datentyp) && ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)) &&
             (sem_ist_offene_ganzzahl(rechts->datentyp) ||
              (sem_ist_offene_dezimalzahl(rechts->datentyp) && ziel->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)))
    {
        sem_untypisiert_umtypen(speicher, semantik, links, ziel, true);
        sem_untypisiert_umtypen(speicher, semantik, rechts, ziel, true);
    }
}

static void
sem_ausdruck_analysieren_kern(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp);

static void
sem_einbettung_anpassen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet);

// Grund, warum ein Typ nicht aus '#!' ins Programm übernommen werden kann; NULL, wenn er keine Adresse enthält.
// Mit `in_vereinigung` ist auch `Text` verboten, weil nicht feststeht, ob das Text-Feld aktiv ist.
static const char*
sem_comptime_adresse_suchen_intern(SEM_datentyp_t* dt, w32 in_vereinigung)
{
    const char* zeiger = "'#!' kann keine Adresse in das Programm übernehmen: Der Ergebnistyp enthält einen Zeiger, eine Sicht oder einen '*dyn'-Wert.";
    if (dt == NULL)
    {
        return NULL;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_TEXT:
            return in_vereinigung
                ? "'#!' kann keine Vereinigung mit einem 'Text'-Feld übernehmen (Zeiger im Text)."
                : NULL;
        case SPF_DATENTYP_ART_ROUTINE:
            return "'#!' kann keinen Routinenwert in das Programm übernehmen.";
        case SPF_DATENTYP_ART_ZEIGER:
        case SPF_DATENTYP_ART_DYN:
        case SPF_DATENTYP_ART_VERTRAG:
            return zeiger;
        case SPF_DATENTYP_ART_FELD:
            return dt->feld.anzahl < 0 ? zeiger : sem_comptime_adresse_suchen_intern(dt->feld.basis, in_vereinigung);
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            if (dt->ist_undurchsichtig)
            {
                return zeiger;
            }
            w32 union_flag = in_vereinigung || dt->art == SPF_DATENTYP_ART_VEREINIGUNG;
            g32 anzahl = bis_feld_anzahl(dt->schablone.eigenschaften);
            for (g32 i = 0; i < anzahl; ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e =
                    bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                const char* grund = e != NULL ? sem_comptime_adresse_suchen_intern(e->datentyp, union_flag) : NULL;
                if (grund != NULL)
                {
                    return grund;
                }
            }
            return NULL;
        }
        case SPF_DATENTYP_ART_VARIANTE:
        {
            g32 anzahl = bis_feld_anzahl(dt->variante.einträge);
            for (g32 i = 0; i < anzahl; ++i)
            {
                SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
                const char* grund = sem_comptime_adresse_suchen_intern(e->einzel_typ, in_vereinigung);
                g32 t_anz = e->art == SYN_VARIANTE_EINTRAG_TUPEL ? bis_feld_anzahl(e->tupel_typen) : 0;
                for (g32 k = 0; k < t_anz && grund == NULL; ++k)
                {
                    grund = sem_comptime_adresse_suchen_intern(*(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k), in_vereinigung);
                }
                if (grund == NULL)
                {
                    grund = sem_comptime_adresse_suchen_intern(e->felder_schablone, in_vereinigung);
                }
                if (grund != NULL)
                {
                    return grund;
                }
            }
            return NULL;
        }
        default:
            return NULL;
    }
}

static const char*
sem_comptime_adresse_suchen(SEM_datentyp_t* dt)
{
    return sem_comptime_adresse_suchen_intern(dt, false);
}

// Systemsymbol zu 'wahr', 'unwahr' oder 'nichts', sonst NULL
static SEM_symbol_t*
sem_literal_symbol(SEM_t* semantik, BIS_text_t name)
{
    if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR)))
    {
        return semantik->typen.symbol_wahr;
    }
    if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_UNWAHR)))
    {
        return semantik->typen.symbol_unwahr;
    }
    if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_NICHTS)))
    {
        return semantik->typen.symbol_nichts;
    }
    return NULL;
}

// Grund, warum eine Routine kein Wert sein kann, sonst NULL
static const char*
sem_routine_kein_wert_grund(const SYN_knoten_t* dekl)
{
    const SYN_knoten_t* routine = dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE
        ? dekl->deklaration->routine.ausdruck : NULL;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return NULL;
    }
    if (routine->ausdruck->routine.eingebaut >= SYN_EINGEBAUT_INFO)
    {
        return "Diese eingebaute Routine wirkt nur am Aufruf und kann kein Wert sein.";
    }
    BIS_feld_t parameter = routine->ausdruck->routine.parameter;
    if (sem_ist_format_signatur(parameter))
    {
        return "Eine Routine mit Formattext kann kein Wert sein: Er wird am Aufruf geprüft. Ein Lambda mit festem "
               "Formattext geht: (x | G32) { Ausgabe(»{}«; x). }.";
    }
    for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
    {
        if (syn_parameter_ist_c_variadisch(bis_feld_zgr_element(parameter, i)))
        {
            return "Eine C-variadische Routine kann kein Wert sein: Ihre Argumente stehen erst am Aufruf fest.";
        }
    }
    return NULL;
}

// Der Typ eines Routinenwerts: ohne Deklaration, damit über den Wert weder Standardwerte noch benamte
// Argumente gelten
static SEM_datentyp_t*
sem_routinenwert_typ(BIS_speicher_t* speicher, const SEM_datentyp_t* dt)
{
    SEM_datentyp_t* erg = sem_datentyp_routine(speicher, dt->routine.parameter, dt->routine.rückgabe, NULL);
    erg->routine.rückgaben = dt->routine.rückgaben;
    erg->routine.rückgabe_namen = dt->routine.rückgabe_namen;
    erg->routine.rückgabe_standards = dt->routine.rückgabe_standards;
    return erg;
}

#include "spf/semantik_lambda.c"
#include "spf/semantik_prägung.c"
#include "spf/semantik_methode.c"
#include "spf/semantik_schranke.c"

// Darf in `ziel` geschrieben werden? Meldet sonst, warum nicht.
static void
sem_zuweisungsziel_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ziel)
{
    if (!sem_ist_lwert(ziel))
    {
        if (ziel->symbol != NULL && ziel->symbol->konst_ausdruck != NULL)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, ziel->spanne,
                bis_text("Zuweisung an eine Konstante ist nicht erlaubt."));
        }
        else if (syn_ist_teilsicht(ziel))
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, ziel->spanne,
                bis_text("Einer Teilsicht b[a..c] lässt sich nichts zuweisen, nur ihren Elementen; "
                         "eine Schleife kopiert sie."));
        }
        else if (ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && ziel->symbol != NULL &&
            ziel->symbol->ist_laufelement)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, ziel->spanne,
                bis_text("Das Element einer »für«-Schleife ist schreibgeschützt; zum Ändern läuft die "
                         "Schleife über den Index (0..länge)."));
        }
        else if (ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && ziel->symbol != NULL &&
            ziel->symbol->art == SYM_KONSTANTE &&
            ziel->symbol->ist_parameter)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, ziel->spanne,
                bis_text("Zuweisung an schreibgeschützte Variable oder Parameter nicht erlaubt."));
        }
        else
        {
            spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                speicher, semantik->diagnostik, ziel->spanne, ziel);
        }
    }
    else if (sem_ist_unveränderlich(ziel))
    {
        spf_diagnostik_melden_fehler_speicher_sicherheit(
            speicher, semantik->diagnostik, ziel->spanne,
            bis_text("Schreiben in einen unveränderlichen Wert (Parameter, Konstante, »für«-Element oder Feld von 'Beliebig') ist nicht erlaubt."));
    }
}

#include "spf/semantik_bindung.c"

#include "spf/semantik_routinenwert.c"
#include "spf/semantik_bündel.c"

// Wahr, wenn eine Erweiterung den Ausdruck nach seiner Prüfung oder statt eines Fehlers ersetzt hat: Dann beginnt sie neu.
// `ist_aufruf_basis`: Er ist `x/M` in `x/M(…)` und gehört zum Aufruf
static w32
sem_ausdruck_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp,
    w32 ist_aufruf_basis)
{
    w32 eingriffe = spf_erweiterung_hat_eingriffe(semantik);

    // Verschachtelte Klammern iterativ entpacken (verhindert tiefe Stack-Rekursion)
    SYN_knoten_t* wurzel = knoten;
    SYN_knoten_t* ziel = knoten;
    g32 klammer_schritte = 0;
    for (;;)
    {
        if (ziel != NULL && ziel->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG)
        {
            SEM_zone_t* zone = semantik->zone;
            semantik->zone = wurzel->herkunft_zone != NULL ? wurzel->herkunft_zone : zone;
            spf_erweiterung_knoten_ersetzen(semantik, ziel);
            semantik->zone = zone;
            continue;
        }
        if (ziel != NULL && ziel->art == AST_KNOTEN_AUSDRUCK_KLAMMER && ziel->ausdruck->klammer.einfügung != NULL)
        {
            SEM_zone_t* zone = semantik->zone;
            semantik->zone = wurzel->herkunft_zone != NULL ? wurzel->herkunft_zone : zone;
            w32 eingesetzt = sem_einfügung_einsetzen(speicher, semantik, ziel);
            semantik->zone = zone;
            if (!eingesetzt)
            {
                wurzel->datentyp = semantik->typen.ungültig;
                ziel->datentyp = semantik->typen.ungültig;
                return false;
            }
        }
        if (ziel == NULL || ziel->art != AST_KNOTEN_AUSDRUCK_KLAMMER || ziel->ausdruck == NULL || klammer_schritte >= 1024)
        {
            w32 ersetzt = false;
            if (eingriffe && ziel != NULL && !(ist_aufruf_basis && ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT))
            {
                SEM_zone_t* zone = semantik->zone;
                semantik->zone = wurzel->herkunft_zone != NULL ? wurzel->herkunft_zone : zone;
                ersetzt = spf_erweiterung_vorher(semantik, ziel);
                semantik->zone = zone;
            }
            if (ersetzt)
            {
                continue;
            }
            break;
        }
        ziel = ziel->ausdruck->klammer.ausdruck;
        klammer_schritte += 1;
    }

    if (ziel == NULL)
    {
        return false;
    }
    w32 gehört_zum_aufruf = ist_aufruf_basis && ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT;
    SPF_eingriff_stand_t stand = spf_erweiterung_stand(semantik);

    if (semantik->rekursion_tiefe >= SEM_MAX_TIEFE)
    {
        sem_melden_zu_tief(speicher, semantik, ziel->spanne);
        ziel->datentyp = semantik->typen.ungültig;
        return false;
    }

    // `Beliebig` hilft keinem Teilausdruck beim Ableiten seines Typs: `&x` entsteht für sich und wird
    // erst als Ganzes umgewandelt. Nur das Kompositum muss den Zieltyp sehen, um abgelehnt zu werden.
    SEM_datentyp_t* innen_erwartet =
        sem_datentyp_ist_beliebig(erwarteter_datentyp) && ziel->art != AST_KNOTEN_AUSDRUCK_KOMPOSITUM
            ? NULL
            : erwarteter_datentyp;
    SEM_zone_t* aufrufer_zone = semantik->zone;
    if (wurzel->herkunft_zone != NULL)
    {
        semantik->zone = wurzel->herkunft_zone;
    }
    semantik->rekursion_tiefe += 1;
    sem_ausdruck_analysieren_kern(speicher, semantik, ziel, innen_erwartet);
    semantik->rekursion_tiefe -= 1;
    w32 ersetzt = eingriffe && semantik->fehlt != 0 &&
        !(gehört_zum_aufruf && semantik->fehlt == SSS_FEHLER_EIGENSCHAFT) &&
        spf_erweiterung_statt_fehler(semantik, ziel, &stand);
    semantik->zone = aufrufer_zone;
    if (ersetzt)
    {
        return true;
    }

    if ((ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT) &&
        !ziel->ist_aufruf_ziel && ziel->symbol != NULL && ziel->symbol->art == SYM_ROUTINE &&
        ziel->symbol->ist_überladen)
    {
        sem_überladung_als_wert_wählen(speicher, semantik, ziel, erwarteter_datentyp);
    }
    if (sem_ist_generische_als_wert(ziel))
    {
        sem_generische_als_wert_wählen(speicher, semantik, ziel, erwarteter_datentyp);
    }

    if ((ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT) &&
        sem_ist_feste_zahl(erwarteter_datentyp))
    {
        sem_untypisiert_umtypen(speicher, semantik, ziel, erwarteter_datentyp, false);
    }

    SYN_knoten_t* k = wurzel;
    while (k != ziel && k != NULL && k->art == AST_KNOTEN_AUSDRUCK_KLAMMER && k->ausdruck != NULL)
    {
        k->datentyp = ziel->datentyp;
        k->symbol   = ziel->symbol;
        k->merkmale = ziel->merkmale;
        k->wert     = ziel->wert;
        k = k->ausdruck->klammer.ausdruck;
    }

    if (sem_name_als_wert_melden(speicher, semantik, wurzel, ziel))
    {
        return false;
    }
    if (eingriffe && !gehört_zum_aufruf && Datentyp_Gültig(ziel->datentyp))
    {
        semantik->zone = wurzel->herkunft_zone != NULL ? wurzel->herkunft_zone : aufrufer_zone;
        ersetzt = spf_erweiterung_nachher(semantik, ziel, &stand);
        semantik->zone = aufrufer_zone;
        if (ersetzt)
        {
            return true;
        }
    }
    sem_einbettung_anpassen(speicher, semantik, wurzel, erwarteter_datentyp);
    sem_selbst_beliebig_prüfen(speicher, semantik, wurzel, erwarteter_datentyp);
    return false;
}

void
sem_ausdruck_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    if (knoten == NULL || semantik == NULL)
    {
        return;
    }
    w32 ist_aufruf_basis = semantik->aufruf_basis == knoten;
    n32 fehlt = semantik->fehlt;
    g32 fehlt_ab = semantik->fehlt_ab;
    semantik->aufruf_basis = NULL;
    semantik->fehlt = 0;
    if (semantik->schöpfer != NULL && semantik->schöpfer->einfügen_im_ausdruck)
    {
        sem_einfügungen_der_kinder(speicher, semantik, knoten);
    }
    while (sem_ausdruck_prüfen(speicher, semantik, knoten, erwarteter_datentyp, ist_aufruf_basis))
    {
        semantik->fehlt = 0;
    }
    // Die fehlende Methode in `x/M(…)` ist ein Fehler des Aufrufs
    if (!ist_aufruf_basis || semantik->fehlt != SSS_FEHLER_EIGENSCHAFT)
    {
        semantik->fehlt = fehlt;
        semantik->fehlt_ab = fehlt_ab;
    }
}

#define SPF_EINBETTEN_MAX_GRÖSSE (64LL * 1024LL * 1024LL)

static w32
sem_einbetten_datei_versuchen(
    SPF_schöpfer_t* schöpfer,
    BIS_speicher_t* speicher,
    BIS_text_t pfad,
    BIS_datei_t* datei,
    w32* zu_groß,
    g64* tatsächliche_größe)
{
    if (schöpfer == NULL || speicher == NULL || pfad.daten == NULL || pfad.größe <= 0 || datei == NULL)
    {
        return false;
    }

    if (schöpfer->datei_leser != NULL)
    {
        BIS_datei_t overlay = {0};
        if (schöpfer->datei_leser(speicher, pfad, &overlay, schöpfer->datei_leser_kontext))
        {
            g64 größe = overlay.größe >= 0 ? overlay.größe : overlay.inhalt.größe;
            if (größe > SPF_EINBETTEN_MAX_GRÖSSE)
            {
                *zu_groß = true;
                *tatsächliche_größe = größe;
                return false;
            }
            *datei = overlay;
            datei->größe = größe;
            return true;
        }
    }

    g64 größe = 0;
    if (!bis_bs_datei_größe(pfad, &größe))
    {
        spf_schöpfer_datei_merken(schöpfer, pfad, SPF_GELESEN_FEHLT, bis_text(""));
        return false;
    }
    if (größe > SPF_EINBETTEN_MAX_GRÖSSE)
    {
        *zu_groß = true;
        *tatsächliche_größe = größe;
        return false;
    }

    if (schöpfer->bs.DateiEinlesen == NULL)
    {
        return false;
    }

    BIS_datei_t roh = {0};
    if (!schöpfer->bs.DateiEinlesen(pfad, &roh))
    {
        return false;
    }

    g64 echte_größe = roh.inhalt.größe >= 0 ? roh.inhalt.größe : 0;
    if (echte_größe > SPF_EINBETTEN_MAX_GRÖSSE)
    {
        bis_bs_datei_freigeben(&schöpfer->bs, &roh);
        *zu_groß = true;
        *tatsächliche_größe = echte_größe;
        return false;
    }

    char* kopie = (char*)speicher->Anfordern(speicher, echte_größe + 1);
    if (kopie == NULL)
    {
        bis_bs_datei_freigeben(&schöpfer->bs, &roh);
        return false;
    }
    if (echte_größe > 0 && roh.inhalt.daten != NULL)
    {
        memcpy(kopie, roh.inhalt.daten, (size_t)echte_größe);
    }
    kopie[echte_größe] = '\0';
    bis_bs_datei_freigeben(&schöpfer->bs, &roh);
    spf_schöpfer_datei_merken(schöpfer, pfad, SPF_GELESEN_INHALT,
        (BIS_text_t){ .daten = kopie, .größe = echte_größe, .länge = echte_größe });

    datei->name = pfad;
    datei->größe = echte_größe;
    datei->inhalt.daten = kopie;
    datei->inhalt.größe = echte_größe;
    datei->inhalt.länge = echte_größe;
    datei->ist_besitzer = false;
    return true;
}

static w32
sem_einbetten_aus_bibliothek_versuchen(
    SPF_schöpfer_t* schöpfer,
    BIS_speicher_t* speicher,
    BIS_text_t dateiname,
    BIS_datei_t* datei,
    BIS_text_t* gefundener_pfad,
    w32* zu_groß,
    g64* tatsächliche_größe)
{
    char verzeichnis[4096];
    if (bis_bs_pfad_ist_absolut(dateiname) || !bis_bs_programm_verzeichnis(verzeichnis, (g64)sizeof(verzeichnis)))
    {
        return false;
    }

    const char* orte[] = { "", "/../d" };
    for (g32 i = 0; i < 2; ++i)
    {
        char voll[8192];
        int n = snprintf(voll, sizeof(voll), "%s%s/%.*s", verzeichnis, orte[i], (int)dateiname.größe, dateiname.daten);
        if (n <= 0 || n >= (int)sizeof(voll))
        {
            continue;
        }
        BIS_text_t kandidat = spf_modul_pfad_normalisieren(speicher, bis_text(voll));
        if (sem_einbetten_datei_versuchen(schöpfer, speicher, kandidat, datei, zu_groß, tatsächliche_größe))
        {
            *gefundener_pfad = kandidat;
            return true;
        }
        if (*zu_groß)
        {
            return false;
        }
    }
    return false;
}

static void
sem_einbetten_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL;
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    if (ausdruck->einbetten.geladen)
    {
        knoten->datentyp = sem_datentyp_feld(speicher, semantik->typen.n8, NULL);
        return;
    }

    SPF_schöpfer_t* schöpfer = semantik->schöpfer;
    BIS_text_t dateiname = ausdruck->einbetten.dateiname;
    BIS_text_t quellpfad = ausdruck->einbetten.quellpfad;
    if (quellpfad.größe <= 0)
    {
        quellpfad = spf_stelle_datei(&knoten->spanne.von).größe > 0
            ? spf_stelle_datei(spf_stelle_ursprung(&knoten->spanne.von))
            : (semantik->asb != NULL ? semantik->asb->dateiname : bis_text(""));
    }

    BIS_datei_t datei = {0};
    BIS_text_t gefundener_pfad = bis_text("");
    w32 zu_groß = false;
    g64 tatsächliche_größe = 0;
    w32 gelesen = false;

    if (schöpfer != NULL && dateiname.daten != NULL && dateiname.größe > 0)
    {
        BIS_text_t aufgelöst = spf_modul_pfad_auflösen(schöpfer, quellpfad, dateiname);
        if (aufgelöst.größe > 0)
        {
            gelesen = sem_einbetten_datei_versuchen(
                schöpfer, speicher, aufgelöst, &datei, &zu_groß, &tatsächliche_größe);
            if (gelesen)
            {
                gefundener_pfad = aufgelöst;
            }
        }
        if (!gelesen && !zu_groß && !bis_text_ist_gleich(aufgelöst, dateiname))
        {
            gelesen = sem_einbetten_datei_versuchen(
                schöpfer, speicher, dateiname, &datei, &zu_groß, &tatsächliche_größe);
            if (gelesen)
            {
                gefundener_pfad = spf_modul_pfad_normalisieren(speicher, dateiname);
            }
        }
        if (!gelesen && !zu_groß)
        {
            gelesen = sem_einbetten_aus_bibliothek_versuchen(
                schöpfer, speicher, dateiname, &datei, &gefundener_pfad, &zu_groß, &tatsächliche_größe);
        }
    }

    if (!gelesen)
    {
        char puffer[512];
        if (zu_groß)
        {
            snprintf(puffer, sizeof(puffer),
                "#einbetten: Datei »%.*s« ist zu groß (%lld Bytes, maximal %lld Bytes / 64 MiB).",
                (int)dateiname.größe, dateiname.daten != NULL ? dateiname.daten : "",
                (long long)tatsächliche_größe, (long long)SPF_EINBETTEN_MAX_GRÖSSE);
        }
        else
        {
            snprintf(puffer, sizeof(puffer),
                "#einbetten: Datei »%.*s« konnte nicht eingelesen werden.",
                (int)dateiname.größe, dateiname.daten != NULL ? dateiname.daten : "");
        }
        char* kopie = (char*)speicher->Anfordern(speicher, (g64)strlen(puffer) + 1);
        strcpy(kopie, puffer);
        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne,
            spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_DATEI_EINLESEN));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    ausdruck->einbetten.aufgelöst = gefundener_pfad;
    ausdruck->einbetten.inhalt = (BIS_text_t){
        .daten = datei.inhalt.daten,
        .größe = datei.größe,
        .länge = datei.größe,
    };
    ausdruck->einbetten.geladen = true;
    knoten->datentyp = sem_datentyp_feld(speicher, semantik->typen.n8, NULL);
}

// Eine Grenze von `b[a..c]` darf wie ein Index jeden Ganzzahltyp haben, unabhängig von der anderen
static void
sem_teilsicht_grenze_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* grenze)
{
    if (grenze == NULL)
    {
        return;
    }
    sem_ausdruck_analysieren(speicher, semantik, grenze, semantik->typen.g64);
    if (Datentyp_Gültig(grenze->datentyp) && !sem_datentyp_ist_ganzzahl(grenze->datentyp))
    {
        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(speicher, semantik->diagnostik, grenze->spanne);
    }
}

// Teilsicht `b[a..c]`, `b[a..=c]`, `b[a..]`, `b[..c]`, `b[..]` (sss-zoe): aus [N]T, []T und [*]T wird []T, aus
// Text wieder Text. Die Basis ist schon analysiert.
static void
sem_teilsicht_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->index.basis;
    SYN_knoten_t* reihe = knoten->ausdruck->index.index;
    sem_teilsicht_grenze_analysieren(speicher, semantik, reihe->ausdruck->reihe.min);
    sem_teilsicht_grenze_analysieren(speicher, semantik, reihe->ausdruck->reihe.max);
    reihe->datentyp = semantik->typen.g64;

    knoten->datentyp = semantik->typen.ungültig;
    SEM_datentyp_t* dt = basis->datentyp;
    if (!Datentyp_Gültig(dt))
    {
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_TEXT)
    {
        knoten->datentyp = dt;
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        knoten->datentyp = dt->feld.anzahl < 0 ? dt : sem_datentyp_feld(speicher, dt->feld.basis, NULL);
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_ZEIGER && dt->zeiger.ist_mehrfach)
    {
        if (reihe->ausdruck->reihe.max == NULL)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, reihe->spanne,
                bis_text("Die Teilsicht eines Mehrfach-Zeigers [*]T braucht ein Ende (p[a..c]), denn er kennt seine Länge nicht."));
            return;
        }
        knoten->datentyp = sem_datentyp_feld(speicher, dt->zeiger.basis, NULL);
        return;
    }
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, basis->spanne,
        spf_fehler(speicher,
            bis_text("Teilsichten b[a..c] gibt es nur auf Feldern [N]T, Sichten []T, Mehrfach-Zeigern [*]T und Text; "
                     "eine Sammlung wie Liste liefert ihre Elemente mit »Sicht()« als []T."),
            SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL));
}

// Bereich `a..b` als Quelle von »für«. Der Knoten trägt danach den Typ der Laufzahl; als Wert gibt es Bereiche
// nicht (sss-vdso), und die Grenzen einer Teilsicht prüft `sem_teilsicht_analysieren`.
static void
sem_reihe_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    // Der Typ des Bereichs ist der der Grenzen; ein Literal nimmt den der anderen Grenze an,
    // zwei Literale ergeben G32
    Syn_Ausdruck* gmin = knoten->ausdruck->reihe.min;
    Syn_Ausdruck* gmax = knoten->ausdruck->reihe.max;
    sem_ausdruck_analysieren(speicher, semantik, gmin, NULL);
    sem_ausdruck_analysieren(speicher, semantik, gmax, NULL);
    if (Datentyp_Gültig(gmin->datentyp) && Datentyp_Gültig(gmax->datentyp) &&
        sem_datentyp_ist_ganzzahl(gmin->datentyp) && sem_datentyp_ist_ganzzahl(gmax->datentyp))
    {
        w32 min_offen = (gmin->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;
        w32 max_offen = (gmax->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0;
        if (min_offen && !max_offen)
        {
            sem_ausdruck_analysieren(speicher, semantik, gmin, gmax->datentyp);
        }
        else if (!min_offen && max_offen)
        {
            sem_ausdruck_analysieren(speicher, semantik, gmax, gmin->datentyp);
        }
        else if (min_offen && max_offen)
        {
            sem_ausdruck_analysieren(speicher, semantik, gmin, semantik->typen.g32);
            sem_ausdruck_analysieren(speicher, semantik, gmax, semantik->typen.g32);
        }
        else if (!sem_datentypen_kompatibel(gmin->datentyp, gmax->datentyp, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, gmax->spanne, gmin->datentyp, gmax->datentyp);
        }
    }

    if (Datentyp_Gültig(gmin->datentyp) &&
        !sem_datentyp_ist_ganzzahl(gmin->datentyp))
    {
        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
            speicher, semantik->diagnostik, gmin->spanne);
    }
    if (Datentyp_Gültig(gmax->datentyp) &&
        !sem_datentyp_ist_ganzzahl(gmax->datentyp))
    {
        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
            speicher, semantik->diagnostik, gmax->spanne);
    }

    knoten->datentyp = Datentyp_Gültig(gmin->datentyp) &&
            sem_datentyp_ist_ganzzahl(gmin->datentyp)
        ? sem_typ_konkretisieren(semantik, gmin->datentyp)
        : semantik->typen.g32;
}

static void
sem_bezeichner_ausdruck_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    // 'wahr', 'unwahr', 'nichts' meinen auch dann das Literal, wenn '@nichts' oder ein Feld sichtbar ist
    SEM_symbol_t* literal = NULL;
    if (!ausdruck->bezeichner.ist_eskapiert)
    {
        literal = sem_literal_symbol(semantik, ausdruck->bezeichner.wert);
    }
    if (literal == NULL)
    {
        if (sem_lambda_einfang_melden(speicher, semantik, knoten->spanne, ausdruck->bezeichner.wert))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        sem_mit_umschreiben(speicher, semantik, knoten);
    }
    if (knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        sem_ausdruck_analysieren_kern(speicher, semantik, knoten, erwarteter_datentyp);
        return;
    }

    SEM_symbol_t* symbol = literal != NULL
        ? literal
        : sem_bezeichner_analysieren(speicher, semantik, ausdruck->bezeichner.wert);
    // '@nichts' ohne eigene Deklaration ist ein unbekannter Name, nicht das Literal
    if (!Symbol_Gültig(symbol) ||
        (ausdruck->bezeichner.ist_eskapiert &&
         symbol == sem_literal_symbol(semantik, ausdruck->bezeichner.wert)))
    {
        if (sem_lokalen_namen_melden(speicher, semantik, NULL, ausdruck->bezeichner.wert, knoten->spanne))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        sem_kann_fehlen(semantik, SSS_FEHLER_NAME);
        spf_diagnostik_melden_fehler_unbekannter_bezeichner(
            speicher, semantik->diagnostik, knoten->spanne, ausdruck->bezeichner.wert);
        sem_korrektur_name(speicher, semantik, semantik->zone, ausdruck->bezeichner.wert, false);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (sem_globale_in_arbeit_melden(speicher, semantik, knoten, symbol) ||
        sem_bibliothek_als_wert_melden(speicher, semantik, knoten->spanne, symbol))
    {
        sem_verweis(semantik, knoten->spanne, symbol);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    g32 merkmale = 0;
    if (symbol->datentyp != NULL && sem_datentyp_ist_arithmetisch(symbol->datentyp))
    {
        merkmale = SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
    }

    knoten->merkmale = merkmale;
    knoten->datentyp = symbol->datentyp;
    knoten->symbol   = symbol;
    sem_verweis(semantik, knoten->spanne, symbol);
    sem_routine_wert_prüfen(speicher, semantik, knoten);
}

static void
sem_index_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* basis = ausdruck->index.basis;
    Syn_Ausdruck* index = ausdruck->index.index;
    basis->ist_aufruf_ziel = true; // ob die Instanz ein Wert wäre, entscheidet dieser Knoten
    sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

    // Pruefen, ob `basis` eine generische Typ- oder Routinen-Vorlage ist: `Option[g32]`, `Tausche[g32]`
    if (basis->symbol != NULL && basis->datentyp != NULL && basis->datentyp->ist_generisch_vorlage)
    {
        if (basis->symbol->art == SYM_DATENTYP && syn_ist_teilsicht(knoten))
        {
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, index->spanne,
                bis_text("Ein Bereich ist kein Typargument."));
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        if (basis->symbol->art == SYM_DATENTYP)
        {
            BIS_Feld(SYN_knoten_t*) targs = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            bis_feld_zgr_hinzufügen(speicher, &targs, index);
            SEM_datentyp_t* inst_dt = sem_generik_typ_instanziieren(speicher, semantik, basis->symbol, targs, knoten->spanne);
            knoten->datentyp = inst_dt;
            knoten->symbol = inst_dt != NULL ? inst_dt->symbol : NULL;
            return;
        }
        else if (basis->symbol->art == SYM_ROUTINE)
        {
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Routinen nehmen keine Typargumente in []: ein Argument an der '?'-Stelle bestimmt den Typ."));
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }

    ausdruck->index.index_methode = NULL;
    ausdruck->index.index_methode_name = bis_text("");
    ausdruck->index.index_param_typ = NULL;

    if (syn_ist_teilsicht(knoten))
    {
        sem_teilsicht_analysieren(speicher, semantik, knoten);
        return;
    }
    SYN_knoten_t* geklammert = index;
    while (geklammert != NULL && geklammert->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        geklammert = geklammert->ausdruck->klammer.ausdruck;
    }
    if (geklammert != NULL && geklammert->art == AST_KNOTEN_AUSDRUCK_REIHE)
    {
        spf_diagnostik_melden_fehler_speicher_sicherheit(
            speicher, semantik->diagnostik, index->spanne,
            bis_text("Der Bereich einer Teilsicht steht ohne Klammern: b[a..c]."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    if (basis->datentyp != NULL && basis->datentyp->art == SPF_DATENTYP_ART_BÜNDEL)
    {
        sem_bündel_index_analysieren(speicher, semantik, knoten);
        return;
    }

    w32 basis_ist_eingebaut = Datentyp_Gültig(basis->datentyp) &&
        (basis->datentyp->art == SPF_DATENTYP_ART_FELD ||
         (basis->datentyp->art == SPF_DATENTYP_ART_ZEIGER && basis->datentyp->zeiger.ist_mehrfach));

    if (basis_ist_eingebaut)
    {
        sem_ausdruck_analysieren(speicher, semantik, index, semantik->typen.g64);

        if (Datentyp_Gültig(index->datentyp) && !sem_datentyp_ist_ganzzahl(index->datentyp))
        {
            spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                speicher, semantik->diagnostik, index->spanne);
        }

        if (basis->datentyp->art == SPF_DATENTYP_ART_FELD)
        {
            knoten->datentyp = basis->datentyp->feld.basis;
        }
        else
        {
            knoten->datentyp = basis->datentyp->zeiger.basis;
        }
    }
    else if (Datentyp_Gültig(basis->datentyp))
    {
        sem_ausdruck_analysieren(speicher, semantik, index, NULL);

        SEM_datentyp_t* ziel_dt = basis->datentyp;
        if (ziel_dt->art == SPF_DATENTYP_ART_ZEIGER && !ziel_dt->zeiger.ist_mehrfach &&
            ziel_dt->zeiger.basis != NULL)
        {
            ziel_dt = ziel_dt->zeiger.basis;
        }

        SEM_impl_eintrag_t* idx_imp = NULL;
        SEM_impl_methode_t* idx_m = NULL;
        if (Datentyp_Gültig(index->datentyp))
        {
            idx_m = sem_vertrag_methode_nach_name_suchen(
                speicher, semantik, ziel_dt, bis_text("MitIndex"), index->datentyp, true,
                bis_text("Index"), &idx_imp);
        }

        if (idx_m != NULL && idx_m->symbol != NULL && idx_m->symbol->datentyp != NULL &&
            bis_feld_anzahl(idx_m->symbol->datentyp->routine.parameter) == 2 &&
            Datentyp_Gültig(idx_m->symbol->datentyp->routine.rückgabe) &&
            idx_m->symbol->datentyp->routine.rückgabe->art == SPF_DATENTYP_ART_ZEIGER &&
            !idx_m->symbol->datentyp->routine.rückgabe->zeiger.ist_mehrfach &&
            idx_m->symbol->datentyp->routine.rückgabe->zeiger.basis != NULL)
        {
            SEM_datentyp_t* p1 = *(SEM_datentyp_t**)bis_feld_zgr_element(
                idx_m->symbol->datentyp->routine.parameter, 1);
            ausdruck->index.index_methode = idx_m->symbol;
            ausdruck->index.index_methode_name = idx_m->ir_name;
            ausdruck->index.index_param_typ = p1;
            knoten->datentyp = idx_m->symbol->datentyp->routine.rückgabe->zeiger.basis;
        }
        else if (basis->datentyp->art == SPF_DATENTYP_ART_ZEIGER && !basis->datentyp->zeiger.ist_mehrfach)
        {
            sem_kann_fehlen(semantik, SSS_FEHLER_OPERATOR);
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Indexzugriff ist nur auf Mehrfach-Zeigern [*]T, Feldern und Typen mit MitIndex erlaubt, nicht auf Einzel-Zeigern *T."));
            knoten->datentyp = semantik->typen.ungültig;
        }
        else
        {
            sem_kann_fehlen(semantik, SSS_FEHLER_OPERATOR);
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, basis->spanne, semantik->typen.ungültig, basis->datentyp);
            knoten->datentyp = semantik->typen.ungültig;
        }
    }
    else
    {
        sem_ausdruck_analysieren(speicher, semantik, index, semantik->typen.g64);
        knoten->datentyp = semantik->typen.ungültig;
    }
}

static void
sem_generik_instanz_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* basis = ausdruck->generik_instanz.basis;
    BIS_feld_t targs = ausdruck->generik_instanz.typ_argumente;
    basis->ist_aufruf_ziel = true; // ob die Instanz ein Wert wäre, entscheidet dieser Knoten
    sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

    if (basis->symbol != NULL && basis->datentyp != NULL && basis->datentyp->ist_generisch_vorlage)
    {
        if (basis->symbol->art == SYM_DATENTYP)
        {
            SEM_datentyp_t* inst_dt = sem_generik_typ_instanziieren(speicher, semantik, basis->symbol, targs, knoten->spanne);
            knoten->datentyp = inst_dt;
            knoten->symbol = inst_dt != NULL ? inst_dt->symbol : NULL;
            return;
        }
        else if (basis->symbol->art == SYM_ROUTINE)
        {
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Routinen nehmen keine Typargumente in []: ein Argument an der '?'-Stelle bestimmt den Typ."));
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }

    spf_diagnostik_melden_fehler_generik(
        speicher, semantik->diagnostik, knoten->spanne,
        bis_text("Ausdruck ist keine generische Vorlage."));
    knoten->datentyp = semantik->typen.ungültig;
}

static void
sem_unär_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* operand = ausdruck->unär.ausdruck;
    SEM_datentyp_t* erw = (ausdruck->unär.op == AST_AUSDRUCK_UNÄR_NEGIERUNG)
        ? semantik->typen.bool_typ
        : erwarteter_datentyp;
    if (ausdruck->unär.op == AST_AUSDRUCK_UNÄR_MINUS)
    {
        SYN_knoten_t* literal = operand;
        while (literal != NULL && literal->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
        {
            literal = literal->ausdruck->klammer.ausdruck;
        }
        if (literal != NULL && literal->art == AST_KNOTEN_AUSDRUCK_GANZZAHL)
        {
            literal->ausdruck->ganzzahl.negiert = true;
        }
    }
    const SYN_knoten_t* adresse_vorher = semantik->adresse_operand;
    semantik->adresse_operand = ausdruck->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE ? operand : NULL;
    sem_ausdruck_analysieren(speicher, semantik, operand, erw);
    semantik->adresse_operand = adresse_vorher;

    if (!Datentyp_Gültig(operand->datentyp))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    if (ausdruck->unär.op != AST_AUSDRUCK_UNÄR_ADRESSE && ausdruck->unär.op != AST_AUSDRUCK_UNÄR_DEREF)
    {
        sem_kann_fehlen(semantik, SSS_FEHLER_OPERATOR);
    }
    if (operand->datentyp->art == SPF_DATENTYP_ART_BÜNDEL && ausdruck->unär.op != AST_AUSDRUCK_UNÄR_ADRESSE)
    {
        sem_bündel_unär_typ_bestimmen(speicher, semantik, knoten);
        return;
    }

    switch (ausdruck->unär.op)
    {
        case AST_AUSDRUCK_UNÄR_MINUS:
        {
            // Schablone oder Variante: `Negierbar/Negiere` (sss-59j)
            SEM_impl_eintrag_t* neg_imp = NULL;
            SEM_impl_methode_t* neg_m = (operand->datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
                                         operand->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
                                         operand->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
                ? sem_vertrag_methode_nach_name_suchen(
                      speicher, semantik, operand->datentyp, bis_text("Negierbar"), NULL, false,
                      bis_text("Negiere"), &neg_imp)
                : NULL;
            if (neg_m != NULL && neg_m->symbol != NULL && neg_m->symbol->datentyp != NULL)
            {
                ausdruck->unär.operator_methode = neg_m->symbol;
                ausdruck->unär.operator_methode_name = neg_m->ir_name;
                knoten->datentyp = neg_m->symbol->datentyp->routine.rückgabe;
            }
            else if (!sem_datentyp_ist_arithmetisch(operand->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, operand->spanne);
                knoten->datentyp = semantik->typen.ungültig;
            }
            else
            {
                knoten->datentyp = operand->datentyp;
                knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            }
        } break;

        case AST_AUSDRUCK_UNÄR_NEGIERUNG:
        {
            if (operand->datentyp->art != SPF_DATENTYP_ART_BOOL)
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, operand->spanne, semantik->typen.bool_typ, operand->datentyp);
            }
            knoten->datentyp = semantik->typen.bool_typ;
        } break;

        case AST_AUSDRUCK_UNÄR_INVERTIERUNG:
        {
            if (!sem_datentyp_ist_ganzzahl(operand->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, operand->spanne);
                knoten->datentyp = semantik->typen.ungültig;
            }
            else
            {
                knoten->datentyp = operand->datentyp;
            }
        } break;

        case AST_AUSDRUCK_UNÄR_ADRESSE:
        {
            if (syn_ist_teilsicht(operand))
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, operand->spanne,
                    bis_text("Eine Teilsicht b[a..c] ist ein berechneter Wert ohne Adresse; sie erst einer "
                             "Variablen zuweisen oder »&b[a]« nehmen."));
                knoten->datentyp = semantik->typen.ungültig;
            }
            else if (sem_ist_bündelbahn(operand))
            {
                sem_bündel_melden(speicher, semantik, operand->spanne,
                    "Eine Bahn hat keine Adresse, das Bündel steht in einem Register. '&v' zeigt auf das ganze Bündel.");
                knoten->datentyp = semantik->typen.ungültig;
            }
            else if (!sem_ist_adressierbar(semantik, operand) || sem_ist_text_eigenschaft(operand))
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                    speicher, semantik->diagnostik, operand->spanne, operand);
                knoten->datentyp = semantik->typen.ungültig;
            }
            else
            {
                if (sem_ist_beliebig_feld(operand))
                {
                    spf_diagnostik_melden_fehler_speicher_sicherheit(
                        speicher, semantik->diagnostik, knoten->spanne,
                        bis_text("Von den Feldern eines 'Beliebig' gibt es keine Adresse."));
                }
                knoten->datentyp = sem_datentyp_zeiger(speicher, operand->datentyp);
            }
        } break;

        case AST_AUSDRUCK_UNÄR_DEREF:
        {
            if (operand->datentyp->art != SPF_DATENTYP_ART_ZEIGER || operand->datentyp->zeiger.basis == NULL ||
                operand->datentyp->zeiger.basis->ist_undurchsichtig)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                    speicher, semantik->diagnostik, operand->spanne, operand);
                knoten->datentyp = semantik->typen.ungültig;
            }
            else
            {
                knoten->datentyp = operand->datentyp->zeiger.basis;
            }
        } break;

        default:
        {
            knoten->datentyp = semantik->typen.ungültig;
        } break;
    }
}

// Typ aus beiden Operanden; läuft erst nach ihnen, damit der große Rahmen nicht unter ihnen liegt
static void
sem_binär_typ_bestimmen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* links = ausdruck->binär.links;
    Syn_Ausdruck* rechts = ausdruck->binär.rechts;

    if (Datentyp_Gültig(links->datentyp) && Datentyp_Gültig(rechts->datentyp))
    {
        sem_kann_fehlen(semantik, SSS_FEHLER_OPERATOR);
    }
    if ((links->datentyp != NULL && links->datentyp->art == SPF_DATENTYP_ART_BÜNDEL) ||
        (rechts->datentyp != NULL && rechts->datentyp->art == SPF_DATENTYP_ART_BÜNDEL))
    {
        sem_bündel_binär_typ_bestimmen(speicher, semantik, knoten);
        return;
    }

    if (sem_ist_logisch(ausdruck->binär.op))
    {
        if (Datentyp_Gültig(links->datentyp) && links->datentyp->art != SPF_DATENTYP_ART_BOOL)
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, links->spanne, semantik->typen.bool_typ, links->datentyp);
        }
        if (Datentyp_Gültig(rechts->datentyp) && rechts->datentyp->art != SPF_DATENTYP_ART_BOOL)
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, rechts->spanne, semantik->typen.bool_typ, rechts->datentyp);
        }

        knoten->datentyp = semantik->typen.bool_typ;
        return;
    }

    sem_operanden_umtypen(speicher, semantik, knoten, erwarteter_datentyp);

    if (!Datentyp_Gültig(links->datentyp) || !Datentyp_Gültig(rechts->datentyp))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    sem_kann_fehlen(semantik, SSS_FEHLER_OPERATOR); // ein Literal, das nicht in den Typ passt, ist keiner

    // Operator-Ueberladung ueber Standard-Vertraege (Addierbar, Subtrahierbar, Multiplizierbar, Dividierbar, Gleich, Ordnung)
    if (links->datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
        links->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
        links->datentyp->art == SPF_DATENTYP_ART_VARIANTE ||
        links->datentyp->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        SEM_operator_verträge_t v = sem_operator_verträge(ausdruck->binär.op);
        const char* v_name = v.vertrag;
        const char* m_name = v.methode;
        const char* mv_name = v.vertrag_mit;
        const char* mm_name = v.methode_mit;
        w32 negieren = v.negieren;
        g32 vgl_op = v.vergleich_op;

        // Anderer Typ rechts: erst der Vertrag mit Typparameter (`MultiplizierbarMit[D32] für Vek2`)
        if (mv_name != NULL && links->datentyp->art != SPF_DATENTYP_ART_GENERIK_PARAM &&
            Datentyp_Gültig(rechts->datentyp) &&
            !sem_datentyp_ist_gleich_nominal(links->datentyp, rechts->datentyp))
        {
            g32 gemischt = sem_operator_gemischt_versuchen(
                speicher, semantik, knoten, mv_name, mm_name, negieren, vgl_op);
            if (gemischt != 0)
            {
                return;
            }
        }

        if (v_name != NULL)
        {
            SEM_symbol_t* vsym = sem_bezeichner_analysieren(speicher, semantik, bis_text((char*)v_name));
            if (vsym != NULL && vsym->art == SYM_DATENTYP && vsym->datentyp != NULL &&
                vsym->datentyp->art == SPF_DATENTYP_ART_VERTRAG &&
                links->datentyp->art == SPF_DATENTYP_ART_GENERIK_PARAM &&
                sem_typ_implementiert_vertrag(semantik, links->datentyp, vsym->datentyp))
            {
                knoten->datentyp = (vgl_op != 0 || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_GLEICH || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_UNGLEICH)
                    ? semantik->typen.bool_typ
                    : links->datentyp;
                return;
            }
            if (links->datentyp->art == SPF_DATENTYP_ART_GENERIK_PARAM)
            {
                w32 hat_schranke = false;
                for (g32 s_i = 0; s_i < bis_feld_anzahl(links->datentyp->generik_param.schranken); ++s_i)
                {
                    SEM_datentyp_t* sc = *(SEM_datentyp_t**)bis_feld_zgr_element(links->datentyp->generik_param.schranken, s_i);
                    if (sc != NULL && sc->symbol != NULL && bis_text_ist_gleich(sc->symbol->name, bis_text((char*)v_name)))
                    {
                        hat_schranke = true;
                        break;
                    }
                }
                if (hat_schranke)
                {
                    knoten->datentyp = (vgl_op != 0 || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_GLEICH || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_UNGLEICH)
                        ? semantik->typen.bool_typ
                        : links->datentyp;
                    return;
                }
            }
            SEM_impl_eintrag_t* op_imp = NULL;
            SEM_impl_methode_t* op_m = NULL;
            if (vsym != NULL && vsym->art == SYM_DATENTYP && vsym->datentyp != NULL &&
                vsym->datentyp->art == SPF_DATENTYP_ART_VERTRAG)
            {
                op_m = sem_methode_für_typ_suchen(
                    speicher, semantik, links->datentyp, bis_text((char*)m_name), vsym->datentyp, &op_imp, NULL);
                if (op_m != NULL && sem_ist_generische_routine(op_m->deklaration))
                {
                    op_m = NULL; // ein eigener Vertrag dieses Namens, kein Operator
                }
            }
            if (op_m == NULL)
            {
                op_m = sem_vertrag_methode_nach_name_suchen(
                    speicher, semantik, links->datentyp, bis_text((char*)v_name), NULL, false, bis_text((char*)m_name), &op_imp);
            }
            if (op_m != NULL && op_m->symbol != NULL && op_m->symbol->datentyp != NULL)
            {
                // Die Methode nimmt `*Ego`: ein anderer Typ rechts würde als dieser gelesen (sss-aml)
                if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, rechts->spanne, links->datentyp, rechts->datentyp);
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                ausdruck->binär.operator_methode = op_m->symbol;
                ausdruck->binär.operator_methode_name = op_m->ir_name;
                ausdruck->binär.operator_negieren = negieren;
                ausdruck->binär.operator_vergleich_op = vgl_op;
                knoten->datentyp = (vgl_op != 0 || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_GLEICH || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_UNGLEICH)
                    ? semantik->typen.bool_typ
                    : op_m->symbol->datentyp->routine.rückgabe;
                return;
            }
        }

        // Gleicher Typ links und rechts, aber nur ein Vertrag mit Typparameter (`MultiplizierbarMit[Vek]`)
        if (mv_name != NULL && links->datentyp->art != SPF_DATENTYP_ART_GENERIK_PARAM &&
            Datentyp_Gültig(rechts->datentyp) &&
            sem_operator_gemischt_versuchen(speicher, semantik, knoten, mv_name, mm_name, negieren, vgl_op) != 0)
        {
            return;
        }

        // Nichts passt: sagen, was fehlt (eine Schablone hat keine eingebauten Operatoren)
        if (v_name != NULL &&
            (links->datentyp->art == SPF_DATENTYP_ART_SCHABLONE || links->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG) &&
            Datentyp_Gültig(rechts->datentyp))
        {
            BIS_text_t text = sem_texte_verbinden(speicher, bis_text("Für den Operator fehlt ein 'impl' auf '"),
                sem_typ_kurzname(speicher, links->datentyp));
            text = sem_texte_verbinden(speicher, text, bis_text("': '"));
            text = sem_texte_verbinden(speicher, text, bis_text((char*)v_name));
            text = sem_texte_verbinden(speicher, text, bis_text("' für gleiche Typen oder '"));
            text = sem_texte_verbinden(speicher, text, bis_text((char*)mv_name));
            text = sem_texte_verbinden(speicher, text, bis_text("[R]' für den Typ '"));
            text = sem_texte_verbinden(speicher, text, sem_typ_kurzname(speicher, rechts->datentyp));
            text = sem_texte_verbinden(speicher, text, bis_text("' rechts."));
            spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne, text);
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }

    // `2,0 * vek`: ein eingebauter Typ links, ein eigener rechts
    else if (links->datentyp->art != SPF_DATENTYP_ART_ZEIGER &&
             (rechts->datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
              rechts->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
              rechts->datentyp->art == SPF_DATENTYP_ART_VARIANTE))
    {
        SEM_operator_verträge_t v = sem_operator_verträge(ausdruck->binär.op);
        if (v.vertrag_mit != NULL)
        {
            if (sem_operator_eingebaut_links_versuchen(speicher, semantik, knoten, v) != 0)
            {
                return;
            }
            if (rechts->datentyp->art != SPF_DATENTYP_ART_VARIANTE)
            {
                BIS_text_t text = sem_texte_verbinden(speicher, bis_text("Für den Operator fehlt ein 'impl "),
                    bis_text((char*)v.vertrag_mit));
                text = sem_texte_verbinden(speicher, text, bis_text("["));
                text = sem_texte_verbinden(speicher, text, sem_typ_kurzname(speicher, rechts->datentyp));
                text = sem_texte_verbinden(speicher, text, bis_text("] für "));
                text = sem_texte_verbinden(speicher, text, sem_typ_kurzname(speicher, links->datentyp));
                text = sem_texte_verbinden(speicher, text, bis_text("'."));
                spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne, text);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
        }
    }

    // Zeigerarithmetik: nur auf Mehrfach-Zeigern [*]T erlaubt, auf Einzel-Zeigern *T verboten
    if ((ausdruck->binär.op == AST_AUSDRUCK_BINÄR_ADDITION ||
         ausdruck->binär.op == AST_AUSDRUCK_BINÄR_SUBTRAKTION) &&
        links->datentyp->art == SPF_DATENTYP_ART_ZEIGER)
    {
        if (!links->datentyp->zeiger.ist_mehrfach)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Zeigerarithmetik ist nur auf Mehrfach-Zeigern [*]T erlaubt, nicht auf Einzel-Zeigern *T."));
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        if (sem_datentyp_ist_ganzzahl(rechts->datentyp))
        {
            knoten->datentyp = links->datentyp;
            return;
        }
        if (ausdruck->binär.op == AST_AUSDRUCK_BINÄR_SUBTRAKTION &&
            rechts->datentyp->art == SPF_DATENTYP_ART_ZEIGER &&
            rechts->datentyp->zeiger.ist_mehrfach)
        {
            knoten->datentyp = semantik->typen.g64;
            return;
        }
        spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
            speicher, semantik->diagnostik, rechts->spanne);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    if ((ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_ADDITION &&
         ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_MODULO) ||
        (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS &&
         ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS) ||
        (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_ADD_UMBRUCH &&
         ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_MUL_UMBRUCH))
    {
        w32 nur_ganzzahl = (ausdruck->binär.op == AST_AUSDRUCK_BINÄR_MODULO ||
                            ausdruck->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS ||
                            ausdruck->binär.op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS ||
                            ausdruck->binär.op == AST_AUSDRUCK_BINÄR_ADD_UMBRUCH ||
                            ausdruck->binär.op == AST_AUSDRUCK_BINÄR_SUB_UMBRUCH ||
                            ausdruck->binär.op == AST_AUSDRUCK_BINÄR_MUL_UMBRUCH);

        if (nur_ganzzahl)
        {
            if (!sem_datentyp_ist_ganzzahl(links->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, links->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
            if (!sem_datentyp_ist_ganzzahl(rechts->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, rechts->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
        }
        else
        {
            if (!sem_datentyp_ist_arithmetisch(links->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, links->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
            if (!sem_datentyp_ist_arithmetisch(rechts->datentyp))
            {
                spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                    speicher, semantik->diagnostik, rechts->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
        }

        if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false) &&
            !sem_datentypen_kompatibel(rechts->datentyp, links->datentyp, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, knoten->spanne, links->datentyp, rechts->datentyp);
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }

        knoten->datentyp = sem_binär_ergebnis_typ(semantik, links->datentyp, rechts->datentyp);
        knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
    }
    else if (ausdruck->binär.op >= AST_AUSDRUCK_BINÄR_GLEICH &&
             ausdruck->binär.op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH)
    {
        if (!sem_datentypen_kompatibel(links->datentyp, rechts->datentyp, false) &&
            !sem_datentypen_kompatibel(rechts->datentyp, links->datentyp, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, knoten->spanne, links->datentyp, rechts->datentyp);
        }
        else if (sem_ist_nutzdaten_variante(links->datentyp) || sem_ist_nutzdaten_variante(rechts->datentyp))
        {
            sem_variante_vergleich_prüfen(speicher, semantik, knoten);
        }
        else if (sem_ist_aggregat_ohne_vergleich(links->datentyp) ||
                 sem_ist_aggregat_ohne_vergleich(rechts->datentyp))
        {
            sem_aggregat_vergleich_melden(speicher, semantik, knoten);
        }

        knoten->datentyp = semantik->typen.bool_typ;
    }
    else
    {
        spf_diagnostik_melden_fehler_unbekannter_ausdruck(
            speicher, semantik->diagnostik, knoten->spanne, knoten);
        knoten->datentyp = semantik->typen.ungültig;
    }
}

// `links_fertig`: der linke Operand ist schon analysiert (sem_binär_analysieren)
static void
sem_binär_operanden_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    w32 links_fertig)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* links = ausdruck->binär.links;
    Syn_Ausdruck* rechts = ausdruck->binär.rechts;
    ausdruck->binär.marke_vergleichen = false;

    if (sem_ist_logisch(ausdruck->binär.op))
    {
        if (!links_fertig)
        {
            sem_ausdruck_analysieren(speicher, semantik, links, semantik->typen.bool_typ);
        }
        sem_ausdruck_analysieren(speicher, semantik, rechts, semantik->typen.bool_typ);
        return;
    }

    // `x == /Name`: die Kurzform nimmt den Typ der anderen Seite an
    w32 gleichheit = ausdruck->binär.op == AST_AUSDRUCK_BINÄR_GLEICH
        || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_UNGLEICH;
    if (gleichheit && links->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
    {
        sem_ausdruck_analysieren(speicher, semantik, rechts, NULL);
        sem_ausdruck_analysieren(speicher, semantik, links, rechts->datentyp);
        return;
    }

    if (!links_fertig)
    {
        sem_ausdruck_analysieren(speicher, semantik, links, NULL);
    }
    SEM_datentyp_t* rechts_erwartet = NULL;
    if (gleichheit && rechts->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
    {
        rechts_erwartet = links->datentyp;
    }
    else if (sem_ist_kompositum(rechts))
    {
        rechts_erwartet = sem_operator_kompositum_typ(speicher, semantik, links->datentyp, ausdruck->binär.op);
    }
    sem_ausdruck_analysieren(speicher, semantik, rechts, rechts_erwartet);
}

// `a + b + c` hängt links ineinander. Diese Kette läuft von innen nach außen in einer Schleife ab und zählt
// deshalb weder zur Tiefe noch belegt sie Stapel.
static void
sem_binär_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    w32 eingriffe = spf_erweiterung_hat_eingriffe(semantik);
    SPF_eingriff_stand_t stand = spf_erweiterung_stand(semantik);
    g32 anzahl = 1;
    for (SYN_knoten_t* k = knoten; sem_kette_links(k) != NULL; k = sem_kette_links(k))
    {
        while (eingriffe && sem_kette_links(k) != NULL && spf_erweiterung_vorher(semantik, sem_kette_links(k)))
        {
        }
        if (sem_kette_links(k) == NULL)
        {
            break;
        }
        anzahl += 1;
    }

    SYN_knoten_t* einzeln = knoten;
    SYN_knoten_t** kette = &einzeln;
    if (anzahl > 1)
    {
        kette = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(SYN_knoten_t*));
        SYN_knoten_t* k = knoten;
        for (g32 i = 0; i < anzahl; ++i)
        {
            kette[i] = k;
            k = k->ausdruck->binär.links;
        }
    }

    for (g32 i = anzahl - 1; i >= 0; --i)
    {
        SEM_datentyp_t* erwartet = erwarteter_datentyp;
        if (i > 0)
        {
            erwartet = sem_ist_logisch(kette[i - 1]->ausdruck->binär.op) ? semantik->typen.bool_typ : NULL;
        }
        semantik->fehlt = 0;
        sem_binär_operanden_analysieren(speicher, semantik, kette[i], i < anzahl - 1);
        sem_binär_typ_bestimmen(speicher, semantik, kette[i], erwartet);
        // Den Abschluss des äußersten Glieds macht `sem_ausdruck_analysieren`
        if (i > 0 && eingriffe &&
            ((semantik->fehlt != 0 && spf_erweiterung_statt_fehler(semantik, kette[i], &stand)) ||
             (Datentyp_Gültig(kette[i]->datentyp) && spf_erweiterung_nachher(semantik, kette[i], &stand))))
        {
            sem_ausdruck_analysieren(speicher, semantik, kette[i], erwartet);
        }
        else if (i > 0)
        {
            sem_einbettung_anpassen(speicher, semantik, kette[i], erwartet);
            sem_selbst_beliebig_prüfen(speicher, semantik, kette[i], erwartet);
        }
    }
}

// Aufruf von `Bit/SchiebeLinks` oder `Bit/SchiebeRechts`; `unwahr`, wenn es keiner ist. Die Argumente prüft er wie
// bei jedem Aufruf, gerechnet wird mit dem angehängten Knoten.
static w32
sem_schieben_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    SYN_eingebaut_e art = sem_selbst_eingebaut(a->aufruf.basis->symbol);
    if (art != SYN_EINGEBAUT_SCHIEBE_LINKS && art != SYN_EINGEBAUT_SCHIEBE_RECHTS)
    {
        return false;
    }
    enum { ZAHL, WEITE, ARGUMENTE };
    a->aufruf.rechenschritt = NULL;
    if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, a->aufruf.basis->symbol->knoten, ARGUMENTE, 0))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return true;
    }
    for (g32 i = 0; i < ARGUMENTE; ++i)
    {
        sem_ausdruck_analysieren(speicher, semantik, bis_feld_zgr_element(a->aufruf.argumente, i), NULL);
    }
    semantik->fehlt = 0;
    // Erst jetzt: eine Erweiterung kann beim Prüfen ein Argument ausgetauscht haben
    SYN_knoten_t* schritt = syn_ausdruck_binär(
        speicher,
        knoten->spanne,
        art == SYN_EINGEBAUT_SCHIEBE_LINKS ? AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS : AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS,
        bis_feld_zgr_element(a->aufruf.argumente, ZAHL),
        bis_feld_zgr_element(a->aufruf.argumente, WEITE));
    sem_binär_typ_bestimmen(speicher, semantik, schritt, erwartet);
    a->aufruf.rechenschritt = schritt;
    knoten->datentyp = schritt->datentyp;
    knoten->merkmale |= schritt->merkmale;
    return true;
}

static void
sem_aufruf_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* basis = ausdruck->aufruf.basis;
    sem_mit_umschreiben(speicher, semantik, basis); // vor der Methodenerkennung
    if (basis != NULL)
    {
        basis->ist_aufruf_ziel = true;
    }

    w32 basis_gemeldet = false; // in `nix/M(…)` ist `nix` schon als Fehler gemeldet

    // Pruefen, ob es ein Varianten-Konstruktor ist: Form/Kreis(5,0) oder /Kreis(5,0)
    if (basis != NULL &&
        (basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ ||
         basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT))
    {
        SEM_datentyp_t* var_dt = NULL;
        BIS_text_t var_name = bis_text("");
        w32 ist_var_konstruktor = false;

        if (basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
        {
            ist_var_konstruktor = true;
            var_name = basis->ausdruck->variante_kurz.name;
            if (Datentyp_Gültig(erwarteter_datentyp) && erwarteter_datentyp->art == SPF_DATENTYP_ART_VARIANTE)
            {
                var_dt = erwarteter_datentyp;
            }
            else
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, basis->spanne,
                    bis_text("Kurzform '/Variante(...)' erfordert einen aus dem Kontext bekannten variante-Typ."));
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
        }
        else if (basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
        {
            Syn_Ausdruck* eb = basis->ausdruck->eigenschaft.basis;
            Syn_Ausdruck* ef = basis->ausdruck->eigenschaft.eigenschaft;
            eb->darf_name_sein = true;
            sem_ausdruck_analysieren(speicher, semantik, eb, NULL);
            basis_gemeldet = eb->datentyp == semantik->typen.ungültig;
            if (Datentyp_Gültig(eb->datentyp) && eb->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
                eb->symbol != NULL && eb->symbol->art == SYM_DATENTYP &&
                ef != NULL && ef->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                sem_datentyp_abschließen(speicher, semantik, eb->datentyp->symbol, eb->datentyp, false);
                if (sem_datentyp_variante_suchen(eb->datentyp, ef->ausdruck->bezeichner.wert) >= 0)
                {
                    ist_var_konstruktor = true;
                    var_dt = eb->datentyp;
                    var_name = ef->ausdruck->bezeichner.wert;
                }
            }
        }

        if (ist_var_konstruktor && var_dt != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, var_dt->symbol, var_dt, false);
            g32 vidx = sem_datentyp_variante_suchen(var_dt, var_name);
            if (vidx < 0)
            {
                spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                    speicher, semantik->diagnostik, basis->spanne, var_dt->symbol, var_name);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(var_dt->variante.einträge, vidx);
            if (basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
            {
                basis->ausdruck->variante_kurz.aufgelöster_index = vidx;
            }
            basis->datentyp = var_dt;
            if (var_dt->symbol != NULL && var_dt->symbol->zone != NULL)
            {
                basis->symbol = spf_sem_zone_symbol_suchen(var_dt->symbol->zone, var_name, false);
                sem_verweis(semantik,
                    basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT
                        ? basis->ausdruck->eigenschaft.eigenschaft->spanne
                        : basis->spanne,
                    basis->symbol);
            }

            g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
            if (eintrag->art == SYN_VARIANTE_EINTRAG_EINZEL)
            {
                if (arg_anz != 1)
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, knoten->spanne,
                        bis_text("Einzel-Payload-Variante erwartet genau 1 Argument."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, 0);
                sem_ausdruck_analysieren(speicher, semantik, arg, eintrag->einzel_typ);
                if (Datentyp_Gültig(eintrag->einzel_typ) && Datentyp_Gültig(arg->datentyp) &&
                    !sem_wert_passt(speicher, semantik, eintrag->einzel_typ, arg))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, arg->spanne, eintrag->einzel_typ, arg->datentyp);
                }
            }
            else if (eintrag->art == SYN_VARIANTE_EINTRAG_TUPEL)
            {
                g32 erw_anz = bis_feld_anzahl(eintrag->tupel_typen);
                if (arg_anz != erw_anz)
                {
                    spf_diagnostik_melden_fehler_variante(
                        speicher, semantik->diagnostik, knoten->spanne,
                        bis_text("Anzahl der Argumente stimmt nicht mit der Tupel-Variante überein."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                for (g32 k = 0; k < erw_anz; ++k)
                {
                    SEM_datentyp_t* t_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(eintrag->tupel_typen, k);
                    SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, k);
                    sem_ausdruck_analysieren(speicher, semantik, arg, t_dt);
                    if (Datentyp_Gültig(t_dt) && Datentyp_Gültig(arg->datentyp) &&
                        !sem_wert_passt(speicher, semantik, t_dt, arg))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, arg->spanne, t_dt, arg->datentyp);
                    }
                }
            }
            else
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Diese Variante kann nicht mit '(...)' konstruiert werden."));
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            knoten->datentyp = var_dt;
            knoten->symbol = basis->symbol;
            return;
        }
    }

    // Methoden-, statische Typ-, UFCS-, dyn- und GenerikParam-Aufrufe: `x/M(...)`, `Typ/Neu(...)`, `Vertrag/M(&x)`, `(Typ als Vertrag)/M(&x)`
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        Syn_Ausdruck* eb = basis->ausdruck->eigenschaft.basis;
        Syn_Ausdruck* ef = basis->ausdruck->eigenschaft.eigenschaft;
        if (eb != NULL && eb->datentyp == NULL)
        {
            eb->darf_name_sein = true;
            sem_ausdruck_analysieren(speicher, semantik, eb, NULL);
        }

        w32 ist_modul = (eb != NULL && eb->symbol != NULL && eb->symbol->art == SYM_MODUL);
        if (!ist_modul && eb != NULL && Datentyp_Gültig(eb->datentyp) &&
            ef != NULL && ef->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            BIS_text_t mname = ef->ausdruck->bezeichner.wert;

            // Methode (oder Routinenfeld) einer eingebetteten Schablone: Empfänger verlängern
            eb = sem_einbettung_pfad(speicher, semantik, eb, mname, ef->spanne);
            if (!sem_assoziiert_umlenken(speicher, semantik, &eb, mname, ef->spanne))
            {
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }
            basis->ausdruck->eigenschaft.basis = eb;

            // Fall A: Dynamischer Dispatch auf `*dyn Vertrag`: `d/Methode(...)`
            if (sem_datentyp_ist_dyn_zeiger(eb->datentyp))
            {
                SEM_datentyp_t* vdt = eb->datentyp->zeiger.basis->dyn.vertrag;
                SEM_vertrag_fund_t gefunden = {0};
                sem_vertrag_methode_suchen(vdt, mname, &gefunden);
                SEM_datentyp_vertrag_methode_t* gefunden_vm = gefunden.methode;
                if (gefunden_vm == NULL)
                {
                    sem_kann_fehlen(semantik, SSS_FEHLER_EIGENSCHAFT);
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, ef->spanne,
                        bis_text("Methode ist im dyn-Vertrag nicht vorhanden."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                if (gefunden.anderer != NULL ||
                    (gefunden.vertrag != vdt && sem_dyn_ober_platz(vdt, gefunden.vertrag) < 0))
                {
                    sem_dyn_methode_melden(speicher, semantik, ef->spanne, mname, &gefunden);
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                vdt = gefunden.vertrag; // Signatur und Platz gelten für den Vertrag, der sie deklariert

                if (sem_ist_generische_routine(gefunden_vm->deklaration))
                {
                    knoten->datentyp = semantik->typen.ungültig; // `*dyn` dieses Vertrags ist schon gemeldet
                    return;
                }

                // Vertragsmethoden-Signatur mit Ego = vdt auflösen
                SEM_zone_t* vz = spf_sem_zone(speicher, bis_text("dyn_call"), sem_vertrag_heimat(semantik, vdt));
                SEM_symbol_t es = sem_symbol_datentyp(speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, bis_text(SCHLÜSSELWORT_EGO_TYP), vdt);
                sem_registrieren_symbol(speicher, semantik, vz, es.name, &es);
                SYN_knoten_t* sk = syn_knoten_klonen(speicher, gefunden_vm->deklaration);
                BIS_Feld(SEM_datentyp_t*) vp = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
                SEM_datentyp_t* mdt = sem_datentyp_routine(speicher, vp, NULL, sk);
                mdt->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
                SEM_symbol_t ms = sem_symbol_datentyp(speicher, sk->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, mname, mdt);
                ms.zone = spf_sem_zone(speicher, mname, vz);
                SEM_zone_t* ges_g = semantik->global;
                semantik->global = vz;
                sem_routine_signatur_vorbereiten(speicher, semantik, &ms, sk);
                semantik->global = ges_g;

                sem_argumente_vorbereiten(speicher, gefunden_vm->deklaration, &ausdruck->aufruf.argumente, knoten->spanne, 1);
                g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
                if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, gefunden_vm->deklaration,
                        bis_feld_anzahl(mdt->routine.parameter), 1))
                {
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                for (g32 ai = 0; ai < arg_anz; ++ai)
                {
                    SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(mdt->routine.parameter, ai + 1);
                    SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, ai);
                    sem_ausdruck_analysieren(speicher, semantik, arg, pdt);
                    if (Datentyp_Gültig(pdt) && Datentyp_Gültig(arg->datentyp) &&
                        !sem_wert_passt(speicher, semantik, pdt, arg))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, arg->spanne, pdt, arg->datentyp);
                    }
                }

                sem_verweis_auf(semantik, mname, ef->spanne, gefunden_vm->deklaration->spanne,
                    SPF_NAME_METHODE, mdt);
                ausdruck->aufruf.ist_dyn_aufruf = true;
                ausdruck->aufruf.dyn_vtable_index = gefunden_vm->vtable_index;
                ausdruck->aufruf.dyn_vertrag_typ = vdt;
                ausdruck->aufruf.empfänger = eb;
                basis->datentyp = mdt;
                knoten->datentyp = mdt->routine.rückgabe != NULL ? mdt->routine.rückgabe : semantik->typen.einheit;
                return;
            }

            // Fall B: Methodenaufruf auf Generik-Typparameter `T` oder `*T` (Definition-Site-Checking!)
            SEM_datentyp_t* eb_ohne_zgr = (eb->datentyp->art == SPF_DATENTYP_ART_ZEIGER && eb->datentyp->zeiger.basis != NULL)
                ? eb->datentyp->zeiger.basis
                : eb->datentyp;
            if (eb->art != AST_KNOTEN_AUSDRUCK_TYP_ALS &&
                eb_ohne_zgr != NULL && eb_ohne_zgr->art == SPF_DATENTYP_ART_GENERIK_PARAM)
            {
                SEM_datentyp_t* von = NULL;
                w32 mehrdeutig = false;
                w32 schranke_mehrdeutig = false;
                w32 sicher = false;
                // Mit einem offenen Typ ausgeprägt gilt die Schranke der Vorlage, nicht die des eingesetzten Typs
                SEM_datentyp_t* schranke = sem_aufruf_schranke(
                    speicher, semantik, knoten, eb_ohne_zgr, mname, &sicher, &schranke_mehrdeutig);
                SEM_datentyp_vertrag_methode_t* gefunden_vm = schranke != NULL && sicher
                    ? sem_vertrag_methode_mit_ober_suchen(schranke, mname, &von)
                    : sem_schranken_methode_suchen(
                        eb_ohne_zgr->generik_param.schranken, mname, &von, &mehrdeutig);
                if (mehrdeutig && schranke != NULL)
                {
                    gefunden_vm = sem_vertrag_methode_mit_ober_suchen(schranke, mname, &von);
                    mehrdeutig = false;
                }
                if (mehrdeutig || schranke_mehrdeutig)
                {
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, ef->spanne,
                        bis_text("Mehrdeutiger Methodenaufruf aus mehreren Verträgen: Bitte Vertrag/Methode(...) verwenden."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                if (gefunden_vm == NULL)
                {
                    spf_diagnostik_melden_fehler_generik(
                        speicher, semantik->diagnostik, ef->spanne,
                        bis_text("Methode ist durch keine Vertragsschranke des Typparameters garantiert."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                w32 über_typ = eb->symbol != NULL && eb->symbol->art == SYM_DATENTYP;
                g32 versatz = !gefunden_vm->ist_methode || über_typ ? 0 : 1; // hinter `T/M(&x; …)` steht `ego` da
                if (!gefunden_vm->ist_methode && !über_typ)
                {
                    sem_ohne_ego_melden(speicher, semantik, ef->spanne, mname, eb_ohne_zgr);
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                sem_vertrag_aufruf_analysieren(speicher, semantik, knoten, eb_ohne_zgr, von, gefunden_vm, versatz);
                return;
            }

            // Fall C: UFCS ueber Vertrag `Vertrag/Methode(&x; ...)` oder `(Typ als Vertrag)/Methode(&x; ...)`
            if (eb->art == AST_KNOTEN_AUSDRUCK_TYP_ALS ||
                (eb->symbol != NULL && eb->symbol->art == SYM_DATENTYP && eb->datentyp->art == SPF_DATENTYP_ART_VERTRAG))
            {
                SEM_datentyp_t* vdt = (eb->art == AST_KNOTEN_AUSDRUCK_TYP_ALS)
                    ? sem_spezifizierung_analysieren(speicher, semantik, eb->ausdruck->typ_als.vertrag_spez)
                    : eb->datentyp;
                SEM_datentyp_t* ziel_t = (eb->art == AST_KNOTEN_AUSDRUCK_TYP_ALS) ? eb->datentyp : NULL;

                g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
                if (ziel_t == NULL && arg_anz > 0)
                {
                    SYN_knoten_t* arg0 = bis_feld_zgr_element(ausdruck->aufruf.argumente, 0);
                    sem_ausdruck_analysieren(speicher, semantik, arg0, NULL);
                    if (Datentyp_Gültig(arg0->datentyp))
                    {
                        ziel_t = (arg0->datentyp->art == SPF_DATENTYP_ART_ZEIGER && arg0->datentyp->zeiger.basis != NULL)
                            ? arg0->datentyp->zeiger.basis
                            : arg0->datentyp;
                    }
                }

                // Von einem offenen Typparameter ist nur bekannt, dass er den Vertrag seiner Schranke erfüllt
                if (ziel_t != NULL && ziel_t->art == SPF_DATENTYP_ART_GENERIK_PARAM &&
                    sem_typ_implementiert_vertrag(semantik, ziel_t, vdt))
                {
                    SEM_datentyp_t* von = NULL;
                    SEM_datentyp_vertrag_methode_t* vm = sem_vertrag_methode_mit_ober_suchen(vdt, mname, &von);
                    if (vm != NULL && von == vdt)
                    {
                        sem_vertrag_aufruf_analysieren(speicher, semantik, knoten, ziel_t, von, vm, 0);
                        return;
                    }
                }

                SEM_impl_eintrag_t* gef_imp = NULL;
                SEM_impl_methode_t* gef_m = sem_methode_für_typ_suchen(speicher, semantik, ziel_t, mname, vdt, &gef_imp, NULL);
                if (gef_m == NULL || gef_m->symbol == NULL)
                {
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, ef->spanne,
                        bis_text("UFCS-Methode für diesen Typ und Vertrag nicht gefunden."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                gef_m = sem_methode_ausprägen(speicher, semantik, knoten, gef_m, 0);
                if (gef_m == NULL)
                {
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }

                SEM_datentyp_t* mdt = gef_m->symbol->datentyp;
                sem_argumente_vorbereiten(speicher, gef_m->deklaration, &ausdruck->aufruf.argumente, knoten->spanne, 0);
                arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
                if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, gef_m->deklaration,
                        bis_feld_anzahl(mdt->routine.parameter), 0))
                {
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                for (g32 ai = 0; ai < arg_anz; ++ai)
                {
                    SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(mdt->routine.parameter, ai);
                    SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, ai);
                    sem_ausdruck_analysieren(speicher, semantik, arg, pdt);
                    if (Datentyp_Gültig(pdt) && Datentyp_Gültig(arg->datentyp) &&
                        !sem_wert_passt(speicher, semantik, pdt, arg))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, arg->spanne, pdt, arg->datentyp);
                    }
                }
                sem_verweis_auf(semantik, mname, ef->spanne, gef_m->deklaration->spanne,
                    SPF_NAME_METHODE, gef_m->symbol->datentyp);
                ausdruck->aufruf.aufgelöste_routine = gef_m->symbol;
                ausdruck->aufruf.monomorph_name = gef_m->ir_name;
                basis->datentyp = mdt;
                basis->symbol = gef_m->symbol;
                knoten->datentyp = mdt->routine.rückgabe != NULL ? mdt->routine.rückgabe : semantik->typen.einheit;
                return;
            }

            // Fall D: Statische assoziierte Funktion auf einem Typ: `Vektor/Neu(1; 2)`, `Liste[g32]/Neu()`
            if (eb->symbol != NULL && eb->symbol->art == SYM_DATENTYP)
            {
                SEM_impl_eintrag_t* gef_imp = NULL;
                w32 mehrdeutig = false;
                SEM_impl_methode_t* gef_m = sem_methode_für_aufruf_suchen(
                    speicher, semantik, knoten, eb->datentyp, mname, &gef_imp, &mehrdeutig);
                if (mehrdeutig)
                {
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, ef->spanne,
                        bis_text("Mehrdeutige Methode: Bitte über Vertrag/Methode(...) eindeutig aufrufen."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                if (gef_m != NULL && gef_m->symbol != NULL)
                {
                    gef_m = sem_methode_überladung_wählen(speicher, semantik, knoten, gef_imp, gef_m, 0);
                    gef_m = sem_methode_ausprägen(speicher, semantik, knoten, gef_m, 0);
                    if (gef_m == NULL)
                    {
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                    SEM_datentyp_t* mdt = gef_m->symbol->datentyp;
                    sem_argumente_vorbereiten(speicher, gef_m->deklaration, &ausdruck->aufruf.argumente, knoten->spanne, 0);
                    g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
                    if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, gef_m->deklaration,
                            bis_feld_anzahl(mdt->routine.parameter), 0))
                    {
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                    for (g32 ai = 0; ai < arg_anz; ++ai)
                    {
                        SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(mdt->routine.parameter, ai);
                        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, ai);
                        sem_ausdruck_analysieren(speicher, semantik, arg, pdt);
                        if (Datentyp_Gültig(pdt) && Datentyp_Gültig(arg->datentyp) &&
                            !sem_wert_passt(speicher, semantik, pdt, arg))
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, arg->spanne, pdt, arg->datentyp);
                        }
                    }
                    sem_verweis_auf(semantik, mname, ef->spanne, gef_m->deklaration->spanne,
                        SPF_NAME_METHODE, gef_m->symbol->datentyp);
                    ausdruck->aufruf.aufgelöste_routine = gef_m->symbol;
                    ausdruck->aufruf.monomorph_name = gef_m->ir_name;
                    basis->datentyp = mdt;
                    basis->symbol = gef_m->symbol;
                    knoten->datentyp = mdt->routine.rückgabe != NULL ? mdt->routine.rückgabe : semantik->typen.einheit;
                    return;
                }
            }

            // Fall E: Instanz-Methodenaufruf auf einem Wert/Zeiger: `v/Länge()`, `ego/Vergleiche(andere)`
            if (eb->symbol == NULL || eb->symbol->art != SYM_DATENTYP)
            {
                SEM_datentyp_t* ziel_t = (eb->datentyp->art == SPF_DATENTYP_ART_ZEIGER && eb->datentyp->zeiger.basis != NULL)
                    ? eb->datentyp->zeiger.basis
                    : eb->datentyp;
                SEM_impl_eintrag_t* gef_imp = NULL;
                w32 mehrdeutig = false;
                SEM_impl_methode_t* gef_m = sem_methode_für_aufruf_suchen(
                    speicher, semantik, knoten, ziel_t, mname, &gef_imp, &mehrdeutig);
                if (mehrdeutig)
                {
                    spf_diagnostik_melden_fehler_vertrag(
                        speicher, semantik->diagnostik, ef->spanne,
                        bis_text("Mehrdeutiger Methodenaufruf aus mehreren Verträgen: Bitte Vertrag/Methode(...) verwenden."));
                    knoten->datentyp = semantik->typen.ungültig;
                    return;
                }
                gef_m = sem_methode_mit_ego(speicher, semantik, gef_imp, gef_m);
                if (gef_m != NULL && gef_m->symbol != NULL && gef_m->ist_methode)
                {
                    gef_m = sem_methode_überladung_wählen(speicher, semantik, knoten, gef_imp, gef_m, 1);
                    gef_m = sem_methode_ausprägen(speicher, semantik, knoten, gef_m, 1);
                    if (gef_m == NULL)
                    {
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                    SEM_datentyp_t* mdt = gef_m->symbol->datentyp;
                    if (sem_selbst_eingebaut(gef_m->symbol) == SYN_EINGEBAUT_WERKBANK_ABONNIERE)
                    {
                        ausdruck->aufruf.ist_abonniere = true;
                        ausdruck->aufruf.ist_methoden_aufruf = true;
                        ausdruck->aufruf.empfänger = eb;
                        ausdruck->aufruf.auto_ref = eb->datentyp->art != SPF_DATENTYP_ART_ZEIGER;
                        ausdruck->aufruf.aufgelöste_routine = gef_m->symbol;
                        sem_verweis_auf(semantik, mname, ef->spanne, gef_m->deklaration->spanne,
                            SPF_NAME_METHODE, mdt);
                        basis->datentyp = mdt;
                        basis->symbol = gef_m->symbol;
                        sem_werkbank_abonniere_analysieren(speicher, semantik, knoten, mdt);
                        return;
                    }
                    sem_argumente_vorbereiten(speicher, gef_m->deklaration, &ausdruck->aufruf.argumente, knoten->spanne, 1);
                    g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
                    if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, gef_m->deklaration,
                            bis_feld_anzahl(mdt->routine.parameter), 1))
                    {
                        knoten->datentyp = semantik->typen.ungültig;
                        return;
                    }
                    for (g32 ai = 0; ai < arg_anz; ++ai)
                    {
                        SEM_datentyp_t* pdt = *(SEM_datentyp_t**)bis_feld_zgr_element(mdt->routine.parameter, ai + 1);
                        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, ai);
                        sem_ausdruck_analysieren(speicher, semantik, arg, pdt);
                        if (Datentyp_Gültig(pdt) && Datentyp_Gültig(arg->datentyp) &&
                            !sem_wert_passt(speicher, semantik, pdt, arg))
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, arg->spanne, pdt, arg->datentyp);
                        }
                    }
                    ausdruck->aufruf.ist_methoden_aufruf = true;
                    ausdruck->aufruf.empfänger = eb;
                    sem_verweis_auf(semantik, mname, ef->spanne, gef_m->deklaration->spanne,
                        SPF_NAME_METHODE, gef_m->symbol->datentyp);
                    ausdruck->aufruf.aufgelöste_routine = gef_m->symbol;
                    ausdruck->aufruf.monomorph_name = gef_m->ir_name;
                    ausdruck->aufruf.auto_ref = (gef_m->ego_ist_zeiger && eb->datentyp->art != SPF_DATENTYP_ART_ZEIGER);
                    ausdruck->aufruf.auto_deref = (!gef_m->ego_ist_zeiger && eb->datentyp->art == SPF_DATENTYP_ART_ZEIGER);
                    basis->datentyp = mdt;
                    basis->symbol = gef_m->symbol;
                    knoten->datentyp = mdt->routine.rückgabe != NULL ? mdt->routine.rückgabe : semantik->typen.einheit;
                    return;
                }
            }
        }
    }

    if (basis_gemeldet)
    {
        basis->datentyp = semantik->typen.ungültig;
    }
    else
    {
        semantik->aufruf_basis = basis;
        sem_ausdruck_analysieren(speicher, semantik, basis, NULL);
    }
    if (!sem_überladung_auflösen(speicher, semantik, knoten))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    // Explizite skalare Typumwandlung: `n8(x)`, `g64(x)`, `n64(x)`, `d64(x)`, `bool(x)`
    // sowie nutzdatenfreie `variante` -> Ganzzahl: `N64(art)`, `N8(art)`, `G32(art)`
    if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP &&
        Datentyp_Gültig(basis->datentyp) &&
        (sem_datentyp_ist_arithmetisch(basis->datentyp) || basis->datentyp->art == SPF_DATENTYP_ART_BOOL) &&
        bis_feld_anzahl(ausdruck->aufruf.argumente) == 1)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, 0);
        sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
        if (Datentyp_Gültig(arg->datentyp) && arg->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
        {
            sem_datentyp_abschließen(speicher, semantik, arg->datentyp->symbol, arg->datentyp, false);
        }
        w32 ist_variante_zu_ganzzahl =
            basis->datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL &&
            Datentyp_Gültig(arg->datentyp) &&
            arg->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
            !arg->datentyp->variante.hat_payload;
        if (Datentyp_Gültig(arg->datentyp) &&
            !sem_datentyp_ist_arithmetisch(arg->datentyp) &&
            arg->datentyp->art != SPF_DATENTYP_ART_BOOL &&
            !ist_variante_zu_ganzzahl)
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, arg->spanne, basis->datentyp, arg->datentyp);
        }
        knoten->datentyp = basis->datentyp;
        return;
    }

    // `Bit/SchiebeLinks` und `SchiebeRechts`: der eine Rechenschritt, den es als Operator nicht gibt
    if (basis != NULL && sem_schieben_analysieren(speicher, semantik, knoten, erwarteter_datentyp))
    {
        return;
    }

    // `Selbst/Info`, `Dahinter` und `Umdeuten` (k/introspection.md)
    if (basis != NULL && sem_selbst_aufruf_analysieren(speicher, semantik, knoten, basis->symbol))
    {
        return;
    }

    // Fall F: Generische Routine: die Argumente an den `?`-Stellen bestimmen die Typen (k/polymorphism.md)
    if (basis != NULL && basis->symbol != NULL && basis->datentyp != NULL &&
        basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE && basis->datentyp->ist_generisch_vorlage &&
        basis->symbol->knoten != NULL)
    {
        SEM_generik_bindung_t bindung;
        if (!sem_generik_aufruf_binden(speicher, semantik, knoten, basis->symbol, 0, &bindung))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        SEM_monomorph_routine_t* mono = sem_generik_routine_instanziieren(
            speicher, semantik, basis->symbol, bindung.typen, bindung.konst, bindung.ist_konst,
            bindung.anzahl, knoten->spanne);
        if (mono == NULL)
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        basis->symbol = mono->symbol;
        basis->datentyp = mono->datentyp;
        ausdruck->aufruf.aufgelöste_routine = mono->symbol;
        ausdruck->aufruf.monomorph_name = mono->schlüssel;
    }
    else if (basis != NULL && basis->symbol != NULL && basis->datentyp != NULL &&
             basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE &&
             basis->datentyp->monomorph_name.größe > 0)
    {
        ausdruck->aufruf.aufgelöste_routine = basis->symbol;
        ausdruck->aufruf.monomorph_name = basis->datentyp->monomorph_name;
    }

    if (!Datentyp_Gültig(basis->datentyp) || basis->datentyp->art != SPF_DATENTYP_ART_ROUTINE)
    {
        if (basis->datentyp == NULL || basis->datentyp->art != SPF_DATENTYP_ART_UNGÜLTIG)
        {
            sem_nicht_aufrufbar_melden(speicher, semantik, knoten);
        }
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    g32 anzahl_parameter = bis_feld_anzahl(basis->datentyp->routine.parameter);
    w32 ist_c_variadisch = basis->datentyp->ist_c_variadisch;
    sem_argumente_vorbereiten(speicher, basis->datentyp->deklaration, &ausdruck->aufruf.argumente, knoten->spanne, 0);
    if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, basis->datentyp->deklaration, anzahl_parameter, 0))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    for (g32 i = 0; i < anzahl_parameter; ++i)
    {
        SEM_datentyp_t* parameter = *(SEM_datentyp_t**)bis_feld_zgr_element(basis->datentyp->routine.parameter, i);
        SYN_knoten_t* argument = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
        sem_ausdruck_analysieren(speicher, semantik, argument, parameter);

        if (Datentyp_Gültig(parameter) && Datentyp_Gültig(argument->datentyp))
        {
            if (parameter->art == SPF_DATENTYP_ART_ZEIGER &&
                parameter->zeiger.basis != NULL &&
                parameter->zeiger.basis->art != SPF_DATENTYP_ART_EINHEIT &&
                argument->symbol == semantik->typen.symbol_nichts)
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, argument->spanne,
                    bis_text("nichts darf keinem Non-Null-Zeigerparameter übergeben werden."));
            }
            else if (!sem_wert_passt(speicher, semantik, parameter, argument))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, argument->spanne, parameter, argument->datentyp);
            }
            else if (basis->datentyp->deklaration != NULL && basis->datentyp->deklaration->deklaration != NULL &&
                     basis->datentyp->deklaration->deklaration->ist_fremd &&
                     sem_datentyp_ist_rückruf(parameter))
            {
                // Callback (k/ffi.md 5.5): nur eine benannte Routine
                sem_fremd_callback_argument_prüfen(
                    speicher, semantik, argument, parameter,
                    Symbol_Gültig(basis->symbol) ? basis->symbol->name : bis_text(""));
            }
        }
    }

    if (ist_c_variadisch)
    {
        BIS_text_t routine_name = Symbol_Gültig(basis->symbol) ? basis->symbol->name : bis_text("");
        sem_fremd_variadisch_analysieren(
            speicher, semantik, &ausdruck->aufruf.argumente, anzahl_parameter, routine_name, basis->datentyp);
    }

    SEM_datentyp_t* rückgabe = basis->datentyp->routine.rückgabe;
    if (rückgabe == NULL)
    {
        rückgabe = semantik->typen.einheit;
        basis->datentyp->routine.rückgabe = rückgabe;
    }

    knoten->datentyp = rückgabe;
}

static void
sem_eigenschaft_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* basis = ausdruck->eigenschaft.basis;
    Syn_Ausdruck* eigenschaft = ausdruck->eigenschaft.eigenschaft;

    basis->darf_name_sein = true;
    sem_ausdruck_analysieren(speicher, semantik, basis, NULL);

    if (eigenschaft == NULL || eigenschaft->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        spf_diagnostik_melden_fehler_bezeichner_erwartet(
            speicher, semantik->diagnostik, eigenschaft != NULL ? eigenschaft->spanne : knoten->spanne);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    BIS_text_t name = eigenschaft->ausdruck->bezeichner.wert;

    // Modulzugriff: Mod/Symbol
    if (basis->symbol != NULL && basis->symbol->art == SYM_MODUL)
    {
        SEM_symbol_t* mod_sym = sem_modul_symbol(basis->symbol->zone, name);
        if (mod_sym == NULL
            && sem_lokalen_namen_melden(speicher, semantik, basis->symbol->zone, name, eigenschaft->spanne))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        if (!Symbol_Gültig(mod_sym) || mod_sym->ist_mit_alias)
        {
            sem_kann_fehlen(semantik, SSS_FEHLER_NAME);
            spf_diagnostik_melden_fehler_unbekannter_bezeichner(
                speicher, semantik->diagnostik, eigenschaft->spanne, name);
            sem_korrektur_name(speicher, semantik, basis->symbol->zone, name, false);
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        sem_verweis(semantik, eigenschaft->spanne, mod_sym);
        if (sem_bibliothek_als_wert_melden(speicher, semantik, eigenschaft->spanne, mod_sym))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        eigenschaft->symbol = mod_sym;
        eigenschaft->datentyp = mod_sym->datentyp;
        knoten->symbol = mod_sym;
        knoten->datentyp = mod_sym->datentyp;
        sem_routine_wert_prüfen(speicher, semantik, knoten);
        return;
    }

    if (!Datentyp_Gültig(basis->datentyp))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    // Eingebaute Typkonstante (`G32/MIN`, `N64/MAX`, `D64/EPSILON`, `T/BITS`, ...)
    if (basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP)
    {
        SEM_typkonst_t tk = {0};
        if (sem_typkonstante_suchen(basis->datentyp, name, &tk))
        {
            SEM_datentyp_t* kdt = tk.typ_ist_n64 ? semantik->typen.n64 : basis->datentyp;
            SYN_knoten_t* kw = syn_ausdruck_ausführen(speicher, eigenschaft->spanne, NULL);
            kw->datentyp = kdt;
            if (tk.art == SPF_TYPKONST_DEZIMAL)
            {
                kw->wert = bis_wert_d64(speicher, tk.dezimal);
            }
            else
            {
                kw->wert = bis_wert_g64(speicher, tk.unten);
                if (tk.art == SPF_TYPKONST_GANZ128)
                {
                    kw->wert->wert_128.oben = tk.oben;
                }
            }

            SEM_symbol_t* ksym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
            *ksym = sem_symbol_datentyp(speicher, eigenschaft->spanne, SYM_KONSTANTE, SYM_BEHANDELT, name, kdt);
            if (tk.art == SPF_TYPKONST_GANZ)
            {
                ksym->hat_konst_wert = true;
                ksym->konst_ganz_wert = tk.unten;
            }
            ksym->konst_ausdruck = kw;
            sem_verweis_auf(semantik, name, eigenschaft->spanne, spf_spanne(), SPF_NAME_KONSTANTE, kdt);
            eigenschaft->symbol = ksym;
            eigenschaft->datentyp = kdt;
            knoten->symbol = ksym;
            knoten->datentyp = kdt;
            knoten->wert = kw->wert;
            return;
        }

        // Generischer Typparameter: Konstante aus Vertragsschranke (Definitionsprüfung)
        if (basis->datentyp->art == SPF_DATENTYP_ART_GENERIK_PARAM)
        {
            g32 s_anz = bis_feld_anzahl(basis->datentyp->generik_param.schranken);
            for (g32 si = 0; si < s_anz; ++si)
            {
                SEM_datentyp_t* vdt = *(SEM_datentyp_t**)bis_feld_zgr_element(basis->datentyp->generik_param.schranken, si);
                if (vdt == NULL || vdt->art != SPF_DATENTYP_ART_VERTRAG) continue;
                g32 k_anz = bis_feld_anzahl(vdt->vertrag.assoziierte_konstanten);
                for (g32 ki = 0; ki < k_anz; ++ki)
                {
                    SYN_knoten_t* vk = bis_feld_zgr_element(vdt->vertrag.assoziierte_konstanten, ki);
                    SYN_knoten_t* vnk = bis_feld_zgr_element(vk->deklaration->namen, 0);
                    if (bis_text_ist_gleich(SynAusdr_Text(vnk).wert, name))
                    {
                        SEM_zone_t* z = spf_sem_zone(
                            speicher, bis_text("vertrag_konst"), sem_vertrag_heimat(semantik, vdt));
                        SEM_symbol_t ego_s = sem_symbol_datentyp(
                            speicher, eigenschaft->spanne, SYM_DATENTYP, SYM_BEHANDELT,
                            bis_text(SCHLÜSSELWORT_EGO_TYP), basis->datentyp);
                        sem_registrieren_symbol(speicher, semantik, z, ego_s.name, &ego_s);
                        SEM_zone_t* vorher = semantik->zone;
                        semantik->zone = z;
                        SEM_datentyp_t* kdt = sem_spezifizierung_analysieren(
                            speicher, semantik, vk->deklaration->spezifizierung);
                        semantik->zone = vorher;
                        if (!Datentyp_Gültig(kdt)) kdt = semantik->typen.ungültig;
                        SEM_symbol_t* ksym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
                        *ksym = sem_symbol_datentyp(speicher, eigenschaft->spanne, SYM_KONSTANTE, SYM_BEHANDELT, name, kdt);
                        ksym->ist_platzhalter = true;
                        sem_verweis_auf(semantik, name, eigenschaft->spanne, vnk->spanne, SPF_NAME_KONSTANTE, kdt);
                        eigenschaft->symbol = ksym;
                        eigenschaft->datentyp = kdt;
                        knoten->symbol = ksym;
                        knoten->datentyp = kdt;
                        return;
                    }
                }
            }
        }

        // Assoziierte Konstante auf Typ: `Typ/MAX` oder `Ego/MAX`, auch die einer eingebetteten Schablone
        if (!sem_assoziiert_umlenken(speicher, semantik, &basis, name, eigenschaft->spanne))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
        ausdruck->eigenschaft.basis = basis;
        if (basis->datentyp->generik_vorlage != NULL)
        {
            sem_impl_für_typ_instanziieren(speicher, semantik, basis->datentyp);
        }
        for (n64 ii = 0; ii < bis_sf_anzahl(&semantik->impls); ++ii)
        {
            SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, ii);
            if (imp->ist_generisch_vorlage || imp->ziel_typ == NULL) continue;
            if (!sem_datentyp_ist_gleich_nominal(imp->ziel_typ, basis->datentyp)) continue;
            for (n64 ki = 0; ki < bis_sf_anzahl(&imp->assoziierte_konstanten); ++ki)
            {
                SEM_impl_assoz_konst_t* ak = bis_sf_element(&imp->assoziierte_konstanten, ki);
                if (bis_text_ist_gleich(ak->name, name))
                {
                    SEM_symbol_t* ksym = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
                    *ksym = sem_symbol_datentyp(speicher, eigenschaft->spanne, SYM_KONSTANTE, SYM_BEHANDELT, name, ak->datentyp);
                    ksym->hat_konst_wert = ak->hat_wert;
                    ksym->konst_ganz_wert = ak->wert;
                    ksym->konst_ausdruck = ak->ausdruck;
                    sem_verweis_auf(semantik, name, eigenschaft->spanne, ak->spanne, SPF_NAME_KONSTANTE, ak->datentyp);
                    eigenschaft->symbol = ksym;
                    eigenschaft->datentyp = ak->datentyp;
                    knoten->symbol = ksym;
                    knoten->datentyp = ak->datentyp;
                    if (ak->ausdruck != NULL && ak->ausdruck->wert != NULL)
                    {
                        knoten->wert = ak->ausdruck->wert;
                    }
                    return;
                }
            }
        }
    }

    if (sem_methode_als_wert_analysieren(speicher, semantik, knoten, basis))
    {
        return;
    }

    // Auto-Deref fuer Feldzugriff ueber Zeiger: `ego/x` wenn `ego | *Vektor`
    SEM_datentyp_t* ziel_dt = basis->datentyp;
    if (ziel_dt->art == SPF_DATENTYP_ART_ZEIGER && ziel_dt->zeiger.basis != NULL)
    {
        ziel_dt = ziel_dt->zeiger.basis;
    }

    // Eingebaute Eigenschaften fuer Slices []T, feste Felder [N]T und text: /länge, /daten
    if ((ziel_dt->art == SPF_DATENTYP_ART_FELD || ziel_dt->art == SPF_DATENTYP_ART_TEXT) &&
        (bis_text_ist_gleich(name, bis_text("länge")) || bis_text_ist_gleich(name, bis_text("daten"))))
    {
        sem_verweis_auf(semantik, name, eigenschaft->spanne, spf_spanne(), SPF_NAME_FELD, NULL);
    }
    if (ziel_dt->art == SPF_DATENTYP_ART_FELD)
    {
        if (bis_text_ist_gleich(name, bis_text("länge")))
        {
            knoten->datentyp = semantik->typen.n64;
            eigenschaft->datentyp = semantik->typen.n64;
            return;
        }
        if (bis_text_ist_gleich(name, bis_text("daten")))
        {
            SEM_datentyp_t* elem = ziel_dt->feld.basis;
            SEM_datentyp_t* ddt = sem_datentyp_mehrfach_zeiger(speicher, elem);
            knoten->datentyp = ddt;
            eigenschaft->datentyp = ddt;
            return;
        }
    }
    else if (ziel_dt->art == SPF_DATENTYP_ART_TEXT)
    {
        if (bis_text_ist_gleich(name, bis_text("länge")))
        {
            knoten->datentyp = semantik->typen.n64;
            eigenschaft->datentyp = semantik->typen.n64;
            return;
        }
        if (bis_text_ist_gleich(name, bis_text("daten")))
        {
            SEM_datentyp_t* ddt = sem_datentyp_mehrfach_zeiger(speicher, semantik->typen.n8);
            knoten->datentyp = ddt;
            eigenschaft->datentyp = ddt;
            return;
        }
    }

    sem_datentyp_abschließen(speicher, semantik, ziel_dt->symbol, ziel_dt, false);

    if (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE || ziel_dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        basis = sem_einbettung_pfad(speicher, semantik, basis, name, eigenschaft->spanne);
        ausdruck->eigenschaft.basis = basis;
        SEM_datentyp_t* verlängert = sem_einbettung_schablone(basis->datentyp);
        if (verlängert != NULL)
        {
            ziel_dt = verlängert;
        }
    }

    SEM_zone_t* feld_zone = (ziel_dt->symbol != NULL) ? ziel_dt->symbol->zone : NULL;
    SEM_symbol_t* feld_sym = (feld_zone != NULL)
        ? spf_sem_zone_symbol_suchen(feld_zone, name, false)
        : NULL;

    if (!Symbol_Gültig(feld_sym) &&
        (sem_gebundene_methode_melden(speicher, semantik, knoten, ziel_dt) ||
         sem_aufruf_ohne_ego_melden(speicher, semantik, knoten, ziel_dt)))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (!Symbol_Gültig(feld_sym))
    {
        sem_kann_fehlen(semantik, SSS_FEHLER_EIGENSCHAFT);
        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
            speicher, semantik->diagnostik, eigenschaft->spanne, ziel_dt->symbol, name);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    sem_verweis(semantik, eigenschaft->spanne, feld_sym);
    eigenschaft->symbol = feld_sym;
    eigenschaft->datentyp = feld_sym->datentyp;
    knoten->symbol = feld_sym;
    knoten->datentyp = feld_sym->datentyp;

    // Pruefen: bei direkter Nutzung einer Variante ohne (...)/{...} muss es eine Einheitsvariante sein
    if (ziel_dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        g32 vidx = sem_datentyp_variante_suchen(ziel_dt, name);
        if (vidx >= 0)
        {
            SEM_datentyp_variante_eintrag_t* ve = bis_feld_zgr_element(basis->datentyp->variante.einträge, vidx);
            if (ve != NULL && ve->art != SYN_VARIANTE_EINTRAG_EINHEIT)
            {
                spf_diagnostik_melden_fehler_variante(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Variante mit Payload erfordert Konstruktor-Argumente."));
            }
        }
    }
}

static void
sem_variante_kurz_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    if (!Datentyp_Gültig(erwarteter_datentyp) || erwarteter_datentyp->art != SPF_DATENTYP_ART_VARIANTE)
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Kurzform '/Variante' erfordert einen aus dem Kontext bekannten variante-Typ."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    sem_datentyp_abschließen(speicher, semantik, erwarteter_datentyp->symbol, erwarteter_datentyp, false);
    g32 vidx = sem_datentyp_variante_suchen(erwarteter_datentyp, ausdruck->variante_kurz.name);
    if (vidx < 0)
    {
        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
            speicher, semantik->diagnostik, knoten->spanne,
            erwarteter_datentyp->symbol, ausdruck->variante_kurz.name);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SEM_datentyp_variante_eintrag_t* ve = bis_feld_zgr_element(erwarteter_datentyp->variante.einträge, vidx);
    if (ve != NULL && ve->art != SYN_VARIANTE_EINTRAG_EINHEIT)
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Variante mit Payload erfordert Konstruktor-Argumente."));
    }
    ausdruck->variante_kurz.aufgelöster_index = vidx;
    knoten->datentyp = erwarteter_datentyp;
    if (erwarteter_datentyp->symbol != NULL && erwarteter_datentyp->symbol->zone != NULL)
    {
        knoten->symbol = spf_sem_zone_symbol_suchen(
            erwarteter_datentyp->symbol->zone, ausdruck->variante_kurz.name, false);
        sem_verweis(semantik, knoten->spanne, knoten->symbol);
    }
    if (!Symbol_Gültig(knoten->symbol))
    {
        sem_verweis_auf(semantik, ausdruck->variante_kurz.name, knoten->spanne, spf_spanne(),
            SPF_NAME_VARIANTENFALL, erwarteter_datentyp);
    }
}

static void
sem_variante_konstrukt_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* basis = ausdruck->variante_konstrukt.basis;
    Syn_Ausdruck* komp = ausdruck->variante_konstrukt.kompositum;
    sem_mit_umschreiben(speicher, semantik, basis); // `Rechteck { … }` nach `mit Form.`
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        basis->darf_name_sein = true;
        sem_ausdruck_analysieren(speicher, semantik, basis, NULL); // meldet einen unbekannten Namen
        if (!Datentyp_Gültig(basis->datentyp))
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }
    SEM_datentyp_t* var_dt = NULL;
    BIS_text_t var_name = bis_text("");

    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
    {
        var_name = basis->ausdruck->variante_kurz.name;
        if (Datentyp_Gültig(erwarteter_datentyp) && erwarteter_datentyp->art == SPF_DATENTYP_ART_VARIANTE)
        {
            var_dt = erwarteter_datentyp;
        }
        else
        {
            spf_diagnostik_melden_fehler_variante(
                speicher, semantik->diagnostik, basis->spanne,
                bis_text("Kurzform '/Variante { ... }' erfordert einen bekannten variante-Typ."));
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }
    else if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        Syn_Ausdruck* eb = basis->ausdruck->eigenschaft.basis;
        Syn_Ausdruck* ef = basis->ausdruck->eigenschaft.eigenschaft;
        eb->darf_name_sein = true;
        sem_ausdruck_analysieren(speicher, semantik, eb, NULL);
        if (Datentyp_Gültig(eb->datentyp) && eb->datentyp->art == SPF_DATENTYP_ART_VARIANTE &&
            ef != NULL && ef->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            var_dt = eb->datentyp;
            var_name = ef->ausdruck->bezeichner.wert;
        }
    }

    if (var_dt == NULL)
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Ungültiger Varianten-Konstruktor."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    sem_datentyp_abschließen(speicher, semantik, var_dt->symbol, var_dt, false);
    g32 vidx = sem_datentyp_variante_suchen(var_dt, var_name);
    if (vidx < 0)
    {
        spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
            speicher, semantik->diagnostik, basis->spanne, var_dt->symbol, var_name);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    SEM_datentyp_variante_eintrag_t* ve = bis_feld_zgr_element(var_dt->variante.einträge, vidx);
    if (ve->art != SYN_VARIANTE_EINTRAG_FELDER || ve->felder_schablone == NULL)
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Variante hat keine benamten Felder für '{ ... }'."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    sem_ausdruck_analysieren(speicher, semantik, komp, ve->felder_schablone);
    ausdruck->variante_konstrukt.aufgelöster_index = vidx;
    basis->datentyp = var_dt;
    knoten->datentyp = var_dt;
    if (var_dt->symbol != NULL && var_dt->symbol->zone != NULL)
    {
        knoten->symbol = spf_sem_zone_symbol_suchen(var_dt->symbol->zone, var_name, false);
        sem_verweis(semantik,
            basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT ? basis->ausdruck->eigenschaft.eigenschaft->spanne
                                                          : basis->spanne,
            knoten->symbol);
    }
}

static void
sem_oder_ergo_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    Syn_Ausdruck* innen = ausdruck->oder_ergo.ausdruck;
    sem_ausdruck_analysieren(speicher, semantik, innen, NULL);

    ausdruck->oder_ergo.ist_option = false;
    ausdruck->oder_ergo.ist_einzelwert = false;
    ausdruck->oder_ergo.fehler_dt = NULL;
    ausdruck->oder_ergo.wandle_sym = NULL;
    ausdruck->oder_ergo.wandle_name = bis_text("");

    SEM_datentyp_t* callee_dt = NULL;
    g32 k = 0;
    if (innen != NULL && innen->art == AST_KNOTEN_AUSDRUCK_AUFRUF &&
        innen->ausdruck->aufruf.basis != NULL &&
        Datentyp_Gültig(innen->ausdruck->aufruf.basis->datentyp) &&
        innen->ausdruck->aufruf.basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE)
    {
        callee_dt = innen->ausdruck->aufruf.basis->datentyp;
        k = bis_feld_anzahl(callee_dt->routine.rückgaben);
    }

    w32 ist_mehrfach = (callee_dt != NULL && k >= 2);
    SEM_datentyp_t* fehler_dt = NULL;
    if (ist_mehrfach)
    {
        fehler_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, k - 1);
    }
    else if (callee_dt != NULL && k == 1)
    {
        fehler_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, 0);
        ausdruck->oder_ergo.ist_einzelwert = true;
    }
    else if (innen != NULL && Datentyp_Gültig(innen->datentyp))
    {
        fehler_dt = innen->datentyp;
        ausdruck->oder_ergo.ist_einzelwert = true;
    }

    if (!Datentyp_Gültig(fehler_dt))
    {
        spf_diagnostik_melden_fehler_ungültiger_ausdruck(
            speicher, semantik->diagnostik, knoten->spanne, knoten);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (fehler_dt->art != SPF_DATENTYP_ART_VARIANTE)
    {
        spf_diagnostik_melden_fehler_variante(
            speicher, semantik->diagnostik, knoten->spanne,
            bis_text("oder_ergo erfordert eine variante als Fehler- oder Option-Wert."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    ausdruck->oder_ergo.fehler_dt = fehler_dt;

    // Umschließende Routine muss eine passende variante als letzten Rückgabewert haben
    SEM_datentyp_t* umg = semantik->aktuelle_routine_typ;
    if (umg == NULL || bis_feld_anzahl(umg->routine.rückgaben) < 1)
    {
        spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
            speicher, semantik->diagnostik, knoten->spanne);
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    g32 umg_k = bis_feld_anzahl(umg->routine.rückgaben);
    SEM_datentyp_t* umg_fehler_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(umg->routine.rückgaben, umg_k - 1);

    // Option[T]-Entpackung: Einzelwert `Option[T]` in Routine mit Rückgabe `Option[U]`
    SEM_datentyp_t* option_etwas_dt = NULL;
    if (ausdruck->oder_ergo.ist_einzelwert &&
        bis_feld_anzahl(fehler_dt->variante.einträge) == 2 &&
        Datentyp_Gültig(umg_fehler_dt) && umg_fehler_dt->art == SPF_DATENTYP_ART_VARIANTE &&
        bis_feld_anzahl(umg_fehler_dt->variante.einträge) == 2)
    {
        SEM_datentyp_variante_eintrag_t* fe0 = bis_feld_zgr_element(fehler_dt->variante.einträge, 0);
        SEM_datentyp_variante_eintrag_t* fe1 = bis_feld_zgr_element(fehler_dt->variante.einträge, 1);
        SEM_datentyp_variante_eintrag_t* ue0 = bis_feld_zgr_element(umg_fehler_dt->variante.einträge, 0);
        SEM_datentyp_variante_eintrag_t* ue1 = bis_feld_zgr_element(umg_fehler_dt->variante.einträge, 1);
        if (bis_text_ist_gleich(fe0->name, bis_text("Nichts")) &&
            fe0->art == SYN_VARIANTE_EINTRAG_EINHEIT && fe0->tag == 0 &&
            bis_text_ist_gleich(fe1->name, bis_text("Etwas")) &&
            fe1->art == SYN_VARIANTE_EINTRAG_EINZEL && fe1->tag == 1 &&
            Datentyp_Gültig(fe1->einzel_typ) &&
            bis_text_ist_gleich(ue0->name, bis_text("Nichts")) &&
            ue0->art == SYN_VARIANTE_EINTRAG_EINHEIT && ue0->tag == 0 &&
            bis_text_ist_gleich(ue1->name, bis_text("Etwas")))
        {
            ausdruck->oder_ergo.ist_option = true;
            option_etwas_dt = fe1->einzel_typ;
        }
    }

    if (!ausdruck->oder_ergo.ist_option)
    {
        if (!sem_datentypen_kompatibel(umg_fehler_dt, fehler_dt, false))
        {
            // Automatische Fehler-Umwandlung über `impl Aus[Q] für ZielFehler`
            SEM_impl_eintrag_t* aus_imp = NULL;
            SEM_impl_methode_t* aus_m = sem_vertrag_methode_nach_name_suchen(
                speicher, semantik, umg_fehler_dt, bis_text("Aus"), fehler_dt, false, bis_text("Wandle"), &aus_imp);
            if (aus_m != NULL && aus_m->symbol != NULL && aus_m->symbol->datentyp != NULL &&
                bis_feld_anzahl(aus_m->symbol->datentyp->routine.parameter) == 1 &&
                sem_datentypen_kompatibel(umg_fehler_dt, aus_m->symbol->datentyp->routine.rückgabe, false))
            {
                ausdruck->oder_ergo.wandle_sym = aus_m->symbol;
                ausdruck->oder_ergo.wandle_name = aus_m->ir_name;
            }
            else
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, knoten->spanne, umg_fehler_dt, fehler_dt);
            }
        }
    }

    // Die übrigen Rückgaben füllt `oder_ergo` mit ihrem Standard, sonst mit null
    for (g32 r = 0; r < umg_k - 1; ++r)
    {
        SEM_datentyp_t* r_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(umg->routine.rückgaben, r);
        if (!sem_rückgabe_hat_standard(umg, r) && Datentyp_Gültig(r_dt) && !sem_datentyp_nullbar(r_dt, true))
        {
            BIS_text_t rn = *(BIS_text_t*)bis_feld_zgr_element(umg->routine.rückgabe_namen, r);
            char nummer[32];
            snprintf(nummer, sizeof(nummer), "Nr. %d", r + 1);
            BIS_text_t bezeichnung = rn.größe > 0 ? rn : bis_text(nummer);
            char text[256];
            snprintf(text, sizeof(text), "»oder_ergo« muss die Rückgabe »%.*s« dieser Routine füllen, "
                "aber null ist dafür kein gültiger Wert. Gib ihr einen Standardwert.",
                (int)bezeichnung.größe, bezeichnung.daten);
            char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
            memcpy(kopie, text, strlen(text) + 1);
            spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne, bis_text(kopie));
        }
    }

    if (ausdruck->oder_ergo.ist_option)
    {
        knoten->datentyp = option_etwas_dt;
    }
    else if (ist_mehrfach)
    {
        knoten->datentyp = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, 0);
    }
    else
    {
        knoten->datentyp = semantik->typen.einheit;
    }
}

// `{ /x; /y }` für eine schablone mit den Feldern x und y: gemeint war `/x = …`, nicht der Fall einer variante
static w32
sem_kompositum_feldwert_fehlt(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* element,
    SEM_datentyp_t* ziel_dt,
    SEM_datentyp_t* erw_feld)
{
    if (element == NULL || element->art != AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ ||
        ziel_dt->art != SPF_DATENTYP_ART_SCHABLONE || ziel_dt->symbol == NULL || ziel_dt->symbol->zone == NULL)
    {
        return false;
    }
    BIS_text_t name = element->ausdruck->variante_kurz.name;
    if (Datentyp_Gültig(erw_feld) && erw_feld->art == SPF_DATENTYP_ART_VARIANTE &&
        sem_datentyp_variante_suchen(erw_feld, name) >= 0)
    {
        return false;
    }
    if (!Symbol_Gültig(spf_sem_zone_symbol_suchen(ziel_dt->symbol->zone, name, false)))
    {
        return false;
    }
    char text[320];
    snprintf(text, sizeof(text), "Dem Feld »%.*s« fehlt ein Wert: '/%.*s = …'.",
        (int)name.größe, name.daten, (int)name.größe, name.daten);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, element->spanne,
        spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_GLIED_ERWARTET));
    return true;
}

// Meldet Elemente ohne Namen, für die `ziel_dt` keinen Platz hat, am ersten überzähligen. Der Senker
// schriebe sie sonst hinter das Feld oder über andere Werte.
static w32
sem_kompositum_zu_viele_elemente(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* ziel_dt)
{
    BIS_feld_t elemente = knoten->ausdruck->kompositum.eigenschaften;
    g64 anzahl = bis_feld_anzahl(elemente);
    if (anzahl == 0 || knoten->ausdruck->kompositum.ist_benamt)
    {
        return false;
    }

    char text[256];
    g64 platz = 0;
    if (ziel_dt->art == SPF_DATENTYP_ART_FELD)
    {
        platz = ziel_dt->feld.anzahl;
        snprintf(text, sizeof(text), "Zu viele Elemente: Das Feld hat Platz für %lld, hier stehen %lld.",
            (long long)platz, (long long)anzahl);
    }
    else if (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE)
    {
        platz = bis_feld_anzahl(ziel_dt->schablone.eigenschaften);
        snprintf(text, sizeof(text), "Zu viele Werte: Die Schablone hat %lld Felder, hier stehen %lld Werte.",
            (long long)platz, (long long)anzahl);
    }
    else if (ziel_dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        return false;
    }
    else
    {
        snprintf(text, sizeof(text), "Dieser Typ hat keine Elemente: Schreibe den Wert ohne »{ }«.");
    }
    if (platz < 0 || anzahl <= platz)
    {
        return false;
    }

    SYN_ausdruck_kompositum_eigenschaft_t* erstes = bis_feld_zgr_element(elemente, (g32)platz);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, erstes->spanne,
        spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_ZU_VIELE_ELEMENTE));
    return true;
}

static void
sem_kompositum_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    SEM_datentyp_t* ziel_dt = NULL;

    if (Spezifizierung_Gültig(ausdruck->kompositum.spezifizierung))
    {
        ziel_dt = sem_spezifizierung_analysieren(speicher, semantik, ausdruck->kompositum.spezifizierung);
        if (ziel_dt != NULL && ziel_dt->symbol != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, ziel_dt->symbol, ziel_dt, false);
        }

        if (Datentyp_Gültig(erwarteter_datentyp) && Datentyp_Gültig(ziel_dt) &&
            !sem_datentypen_kompatibel(erwarteter_datentyp, ziel_dt, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, knoten->spanne, erwarteter_datentyp, ziel_dt);
        }
    }
    else if (Datentyp_Gültig(erwarteter_datentyp))
    {
        ziel_dt = erwarteter_datentyp;
        if (ziel_dt->symbol != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, ziel_dt->symbol, ziel_dt, false);
        }
    }

    // Anonymes Kompositum (kein Zieltyp bekannt)
    if (ziel_dt == NULL)
    {
        SEM_datentyp_t* anon = sem_datentyp_schablone(speicher, NULL);
        anon->merkmale |= SPF_DATENTYP_MERKMAL_ANONYM;

        SEM_zone_t* z = spf_sem_zone(speicher, bis_text("<anonymes kompositum>"), semantik->zone);
        SEM_symbol_t* sym = sem_symbol_zone(speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, z->name, z);
        sym->datentyp = anon;
        anon->symbol = sym;

        g64 versatz = 0;
        g64 max_ausr = 1;
        g32 anzahl = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);

        for (g32 i = 0; i < anzahl; ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);
            if (!e->ist_benamt)
            {
                spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(
                    speicher, semantik->diagnostik, e->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, NULL);
            SEM_datentyp_t* e_dt = sem_typ_konkretisieren(semantik, e->ausdruck->datentyp);
            if (!Datentyp_Gültig(e_dt))
            {
                spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, e->spanne);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            g64 ausr = e_dt->ausrichtung > 0 ? e_dt->ausrichtung : 1;
            if (ausr > max_ausr) max_ausr = ausr;
            versatz = sem_datentyp_ausrichten(versatz, ausr);

            if (!sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, anon, e_dt, versatz, e->name))
            {
                spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                    speicher, semantik->diagnostik, e->spanne, e->name);
                knoten->datentyp = semantik->typen.ungültig;
                return;
            }

            SEM_symbol_t f_sym = sem_symbol_datentyp(speicher, e->spanne, SYM_VARIABLE, SYM_BEHANDELT, e->name, e_dt);
            e->ausdruck->symbol = sem_registrieren_symbol(speicher, semantik, z, e->name, &f_sym);
            versatz += e_dt->größe;
        }

        anon->ausrichtung = max_ausr;
        anon->größe = sem_datentyp_ausrichten(versatz, max_ausr);
        anon->status = SPF_DATENTYP_STATUS_BEHANDELT;
        anon->ist_abgeschlossen = true;

        knoten->datentyp = anon;
        knoten->symbol = sym;
        return;
    }

    knoten->datentyp = ziel_dt;
    if (!Datentyp_Gültig(ziel_dt))
    {
        return;
    }

    // Ein zusammengesetztes `Beliebig` könnte Typ und Adresse beliebig paaren
    if (sem_datentyp_ist_beliebig(ziel_dt) &&
        !sem_selbst_ist_modul_datei(knoten->spanne, ziel_dt->deklaration))
    {
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne,
            bis_text("»Selbst/Beliebig« lässt sich nicht zusammensetzen; es entsteht aus »&name« "
                     "oder aus »Selbst/Dahinter«."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    // `[]T` und `Text` sind Verbunde { daten; länge } und werden mit genau diesen Namen gebaut
    w32 ist_slice_ziel = (ziel_dt->art == SPF_DATENTYP_ART_FELD && ziel_dt->feld.anzahl == -1)
        || ziel_dt->art == SPF_DATENTYP_ART_TEXT;
    if (ausdruck->kompositum.ist_benamt &&
        ziel_dt->art != SPF_DATENTYP_ART_SCHABLONE && ziel_dt->art != SPF_DATENTYP_ART_VEREINIGUNG &&
        !ist_slice_ziel)
    {
        spf_diagnostik_melden_fehler_benamte_eigenschaft(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }

    if (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE || ziel_dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        sem_datentyp_abschließen(speicher, semantik, ziel_dt->symbol, ziel_dt, false);
        sem_einbettung_kompositum_gruppieren(speicher, semantik, knoten, ziel_dt);
    }

    g32 anzahl = bis_feld_anzahl(ausdruck->kompositum.eigenschaften);
    if (ist_slice_ziel && anzahl > 0 && !ausdruck->kompositum.ist_benamt)
    {
        spf_diagnostik_melden_fehler_sicht_aus_liste(speicher, semantik->diagnostik, knoten->spanne);
        return;
    }
    if (ziel_dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        if (anzahl > 0 && !ausdruck->kompositum.ist_benamt)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("In einem Vereinigungs-Literal muss das Feld benannt werden ('{ /feld = wert }')."));
            return;
        }
        if (anzahl > 1)
        {
            spf_diagnostik_melden_fehler_speicher_sicherheit(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("In einem Vereinigungs-Literal darf höchstens ein Feld angegeben werden."));
            return;
        }
        if (anzahl == 0 && !sem_datentyp_nullbar(ziel_dt, true))
        {
            sem_fehler_wert_fehlt(speicher, semantik, knoten->spanne, "Ein Feld der Vereinigung",
                ziel_dt->symbol != NULL ? ziel_dt->symbol->name : bis_text(""));
        }
    }
    if (ziel_dt->art == SPF_DATENTYP_ART_BÜNDEL && !sem_bündel_literal_prüfen(speicher, semantik, knoten, ziel_dt))
    {
        return;
    }
    BIS_tabelle_t* gesehene_felder = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, gesehene_felder, 16);

    if (ziel_dt->art != SPF_DATENTYP_ART_BÜNDEL && sem_kompositum_zu_viele_elemente(speicher, semantik, knoten, ziel_dt) &&
        ziel_dt->art != SPF_DATENTYP_ART_FELD)
    {
        // Ohne Feld dazu fehlt den überzähligen Werten der Typ: nur die passenden prüfen, keine Folgefehler
        anzahl = ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE
            ? bis_feld_anzahl(ziel_dt->schablone.eigenschaften) : 0;
    }

    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(ausdruck->kompositum.eigenschaften, i);

        if (ausdruck->kompositum.ist_benamt && !e->ist_benamt)
        {
            spf_diagnostik_melden_fehler_alle_benamt(speicher, semantik->diagnostik, e->ausdruck->spanne);
            return;
        }

        if (e->ist_benamt)
        {
            if (bis_tabelle_enthält(gesehene_felder, e->name))
            {
                spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                    speicher, semantik->diagnostik, e->spanne, e->name);
                continue;
            }
            bis_tabelle_setzen(speicher, gesehene_felder, e->name, e);

            if (ist_slice_ziel)
            {
                SEM_datentyp_t* erw_feld = NULL;
                if (bis_text_ist_gleich(e->name, bis_text("daten")))
                {
                    erw_feld = sem_datentyp_mehrfach_zeiger(speicher,
                        ziel_dt->art == SPF_DATENTYP_ART_TEXT ? semantik->typen.n8 : ziel_dt->feld.basis);
                }
                else if (bis_text_ist_gleich(e->name, bis_text("länge")))
                {
                    erw_feld = semantik->typen.n64;
                }
                else
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher, semantik->diagnostik, e->spanne, NULL, e->name);
                    continue;
                }
                sem_verweis_auf(semantik, e->name, e->spanne, spf_spanne(), SPF_NAME_FELD, erw_feld);
                sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, erw_feld);
                if (Datentyp_Gültig(erw_feld) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                    !sem_wert_passt(speicher, semantik, erw_feld, e->ausdruck))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, e->ausdruck->spanne, erw_feld, e->ausdruck->datentyp);
                }
                continue;
            }

            SEM_symbol_t* feld_sym = (ziel_dt->symbol != NULL && ziel_dt->symbol->zone != NULL)
                ? spf_sem_zone_symbol_suchen(ziel_dt->symbol->zone, e->name, false)
                : NULL;

            if (!Symbol_Gültig(feld_sym))
            {
                spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                    speicher, semantik->diagnostik, e->spanne, ziel_dt->symbol, e->name);
                continue;
            }

            sem_verweis(semantik, e->spanne, feld_sym);
            sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, feld_sym->datentyp);
            if (Datentyp_Gültig(feld_sym->datentyp) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                !sem_wert_passt(speicher, semantik, feld_sym->datentyp, e->ausdruck))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, e->ausdruck->spanne, feld_sym->datentyp, e->ausdruck->datentyp);
            }
        }
        else
        {
            SEM_datentyp_t* erw_feld = NULL;
            if (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE &&
                i < bis_feld_anzahl(ziel_dt->schablone.eigenschaften))
            {
                SEM_datentyp_schablone_eigenschaft_t* se =
                    bis_feld_zgr_element(ziel_dt->schablone.eigenschaften, i);
                erw_feld = se->datentyp;
            }
            else if (ziel_dt->art == SPF_DATENTYP_ART_FELD)
            {
                erw_feld = ziel_dt->feld.basis;
            }
            else if (ziel_dt->art == SPF_DATENTYP_ART_BÜNDEL)
            {
                erw_feld = ziel_dt->bündel.basis;
            }

            if (sem_kompositum_feldwert_fehlt(speicher, semantik, e->ausdruck, ziel_dt, erw_feld))
            {
                e->ausdruck->datentyp = semantik->typen.ungültig;
                continue;
            }
            sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, erw_feld);
            if (Datentyp_Gültig(erw_feld) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                !sem_wert_passt(speicher, semantik, erw_feld, e->ausdruck))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, e->ausdruck->spanne, erw_feld, e->ausdruck->datentyp);
            }
        }
    }

    // Ausgelassene Felder bekommen ihren Standard oder null; ist null kein gültiger Wert, fehlt etwas
    if (ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE && !ziel_dt->ist_umgebung)
    {
        g32 felder_anz = bis_feld_anzahl(ziel_dt->schablone.eigenschaften);
        for (g32 f = 0; f < felder_anz; ++f)
        {
            SEM_datentyp_schablone_eigenschaft_t* se = bis_feld_zgr_element(ziel_dt->schablone.eigenschaften, f);
            w32 gegeben = ausdruck->kompositum.ist_benamt ? bis_tabelle_enthält(gesehene_felder, se->name) : f < anzahl;
            if (!gegeben && se->standard == NULL && Datentyp_Gültig(se->datentyp) &&
                !sem_datentyp_nullbar(se->datentyp, true))
            {
                sem_fehler_wert_fehlt(speicher, semantik, knoten->spanne, "Das Feld", se->name);
            }
        }
    }
    else if (ziel_dt->art == SPF_DATENTYP_ART_FELD && ziel_dt->feld.anzahl > anzahl &&
             !ausdruck->kompositum.ist_benamt && Datentyp_Gültig(ziel_dt->feld.basis) &&
             !sem_datentyp_nullbar(ziel_dt->feld.basis, true))
    {
        sem_fehler_wert_fehlt(speicher, semantik, knoten->spanne, "Ein Element des Felds", bis_text(""));
    }
}

// `#code { … }`: Geprüft werden nur die Lücken; der Rest bekommt seine Bedeutung an der Einfügestelle
static void
sem_code_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    const SYN_code_t* code = knoten->ausdruck->code;
    // Kein `symbol`: Mit dem des Typs gälte `(#code { … })/Knoten()` als Ruf am Typ
    knoten->datentyp = semantik->typen.code;
    for (g32 i = 0; i < bis_feld_anzahl(code->lücken); ++i)
    {
        const SYN_code_lücke_t* l = bis_feld_zgr_element(code->lücken, i);
        sem_ausdruck_analysieren(speicher, semantik, l->ausdruck, NULL);
        const SEM_datentyp_t* dt = l->ausdruck->datentyp;
        if (Datentyp_Gültig(dt) && dt->art != SPF_DATENTYP_ART_TEXT && dt->art != SPF_DATENTYP_ART_CODE)
        {
            spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, l->ausdruck->spanne,
                spf_fehler(speicher, bis_text("Eine Lücke nimmt einen Text oder Code auf, keinen anderen Wert."),
                    SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL));
        }
    }
    if (bis_feld_anzahl(code->lücken) == 0)
    {
        knoten->wert = bis_wert_text(speicher, code->ende);
    }
}

static void
sem_ausdruck_analysieren_kern(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* erwarteter_datentyp)
{
    if (knoten == NULL)
    {
        return;
    }

    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    // Literale bekommen kein `symbol`: Mit dem des Typs gälte `"abc"/M()` als Ruf am Typ
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            knoten->datentyp = (erwarteter_datentyp != NULL && erwarteter_datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
                ? erwarteter_datentyp
                : semantik->typen.literal_dezimalzahl;
            knoten->wert = bis_wert_d64(speicher, ausdruck->dezimalzahl.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL | SPF_SEM_OPERAND_MERKMAL_ARITHMETISCH;
            if (erwarteter_datentyp != NULL &&
                (erwarteter_datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL ||
                 erwarteter_datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL))
            {
                knoten->datentyp = erwarteter_datentyp;
            }
            else
            {
                // Ohne Typvorgabe: wie G32, und nur wenn der Wert nicht passt wie G64 bzw. N64
                n64 betrag = (n64)ausdruck->ganzzahl.wert;
                n64 zugabe = ausdruck->ganzzahl.negiert ? 1 : 0;
                n64 oben = (n64)ausdruck->ganzzahl.hoch;
                if (oben != 0)
                {
                    w32 passt_g128 = oben <= (n64)INT64_MAX ||
                        (zugabe != 0 && betrag == 0 && oben == (n64)INT64_MAX + 1);
                    knoten->datentyp = passt_g128 ? semantik->typen.literal_g128 : semantik->typen.literal_n128;
                }
                else if (betrag <= (n64)INT32_MAX + zugabe)
                {
                    knoten->datentyp = semantik->typen.literal_ganzzahl;
                }
                else
                {
                    knoten->datentyp = betrag <= (n64)INT64_MAX + zugabe
                        ? semantik->typen.literal_g64 : semantik->typen.literal_n64;
                }
            }
            sem_literal_bereich_prüfen(speicher, semantik, knoten);
            knoten->wert = bis_wert_g64(speicher, ausdruck->ganzzahl.normiert);
        } break;

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            knoten->merkmale |= SPF_SEM_OPERAND_MERKMAL_LITERAL;
            knoten->datentyp = semantik->typen.text;
            knoten->wert = bis_wert_text(speicher, ausdruck->text.wert);
        } break;

        case AST_KNOTEN_AUSDRUCK_EINBETTEN:
        {
            sem_einbetten_analysieren(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_CODE:
        {
            sem_code_analysieren(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_UNDEFINIERT:
        {
            if (Datentyp_Gültig(erwarteter_datentyp))
            {
                knoten->datentyp = erwarteter_datentyp;
            }
            else
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("undefiniert erfordert eine explizite Typangabe (z. B. x | [64]N8 = undefiniert.)."));
                knoten->datentyp = semantik->typen.ungültig;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            Syn_Ausdruck* innen = ausdruck->klammer.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, innen, erwarteter_datentyp);
            if (innen != NULL)
            {
                knoten->datentyp = innen->datentyp;
                knoten->symbol   = innen->symbol;
                knoten->merkmale = innen->merkmale;
                knoten->wert     = innen->wert;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            sem_bezeichner_ausdruck_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            sem_index_analysieren(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
        {
            sem_generik_instanz_analysieren(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_TYP:
        {
            if (ausdruck->typ.spezifizierung->art == AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE)
            {
                spf_diagnostik_melden_fehler_routinenwert(speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Hier steht ein Routinentyp statt eines Werts. Einem Lambda fehlt der Rumpf: (x | G32) -> G32 { … }."));
                knoten->datentyp = semantik->typen.ungültig;
                break;
            }
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Ein Typ steht nur als Argument für einen Parameter '?T | typ'."));
            knoten->datentyp = semantik->typen.ungültig;
        } break;

        case AST_KNOTEN_AUSDRUCK_TYP_ALS:
        {
            SEM_datentyp_t* t_dt = sem_spezifizierung_analysieren(speicher, semantik, ausdruck->typ_als.typ_spez);
            SEM_datentyp_t* v_dt = sem_spezifizierung_analysieren(speicher, semantik, ausdruck->typ_als.vertrag_spez);
            if (!Datentyp_Gültig(v_dt) || v_dt->art != SPF_DATENTYP_ART_VERTRAG)
            {
                spf_diagnostik_melden_fehler_vertrag(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("(Typ als Vertrag) erwartet einen gültigen vertrag."));
            }
            knoten->datentyp = t_dt;
            knoten->symbol = t_dt != NULL ? t_dt->symbol : NULL;
        } break;

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            sem_unär_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            sem_binär_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            sem_aufruf_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
            sem_bündel_aufruf_prüfen(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            sem_eigenschaft_analysieren(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
        {
            sem_variante_kurz_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
        {
            sem_variante_konstrukt_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_WEICHE:
        {
            knoten->datentyp = sem_weiche_analysieren(
                speicher, semantik, knoten->spanne,
                ausdruck->weiche.ausdruck, ausdruck->weiche.muster,
                erwarteter_datentyp, true, NULL, NULL);
        } break;

        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
        {
            sem_variadisch_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
        {
            sem_oder_ergo_analysieren(speicher, semantik, knoten);
        } break;

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            sem_kompositum_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        case AST_KNOTEN_AUSDRUCK_REIHE:
        {
            sem_reihe_analysieren(speicher, semantik, knoten);
            spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne,
                spf_fehler(speicher,
                    bis_text("Ein Bereich a..b ist kein Wert; er steht nur in »für«, in Mustern und als "
                             "Teilsicht b[a..c]."),
                    SPF_FEHLER_KENNUNG_UNGÜLTIGER_BEREICH_ANWEISUNG));
            knoten->datentyp = semantik->typen.ungültig;
        } break;

        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        {
            sem_ausdruck_analysieren(speicher, semantik, ausdruck->ausführen.ausdruck, erwarteter_datentyp);
            if (ausdruck->ausführen.ausdruck != NULL)
            {
                knoten->datentyp = ausdruck->ausführen.ausdruck->datentyp;
            }
            // Adressen der VM sind im erstellten Programm ungültig
            const char* grund = Datentyp_Gültig(knoten->datentyp) && !semantik->ergebnis_mit_typen
                ? sem_comptime_adresse_suchen(knoten->datentyp) : NULL;
            if (grund != NULL)
            {
                spf_diagnostik_melden_fehler_comptime_ergebnis(
                    speicher, semantik->diagnostik, knoten->spanne, bis_text((char*)grund));
                knoten->datentyp = semantik->typen.ungültig;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_ROUTINE:
        {
            if (ausdruck->routine.prägung_ziel != NULL)
            {
                sem_prägung_ausdruck_analysieren(speicher, semantik, knoten);
                break;
            }
            sem_lambda_analysieren(speicher, semantik, knoten, erwarteter_datentyp);
        } break;

        default:
        {
            if (!knoten->fehler_gemeldet)
            {
                spf_diagnostik_melden_fehler_unbekannter_ausdruck(
                    speicher, semantik->diagnostik, knoten->spanne, knoten);
            }
            knoten->datentyp = semantik->typen.ungültig;
        } break;
    }
}
/* }}} */

/* anweisung analysieren {{{ */
static w32
sem_anweisung_analysieren_kern(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* ziel_typ);

w32
sem_anweisung_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* ziel_typ)
{
    if (knoten == NULL || semantik == NULL)
    {
        return false;
    }

    if (semantik->rekursion_tiefe >= SEM_MAX_TIEFE)
    {
        sem_melden_zu_tief(speicher, semantik, knoten->spanne);
        return false;
    }

    if (semantik->schöpfer != NULL && semantik->schöpfer->einfügen_im_ausdruck)
    {
        sem_einfügungen_der_kinder(speicher, semantik, knoten);
    }

    // Den Block um die Anweisungen der Dateiebene hat niemand geschrieben
    w32 eingriffe = spf_erweiterung_hat_eingriffe(semantik) &&
        knoten != semantik->hauptblock && knoten != semantik->globale_anweisungen;
    for (;;)
    {
        if (knoten->art == AST_KNOTEN_ANWEISUNG_ERWEITERUNG)
        {
            spf_erweiterung_knoten_ersetzen(semantik, knoten);
            continue;
        }
        if (eingriffe && spf_erweiterung_vorher(semantik, knoten))
        {
            continue;
        }
        SPF_eingriff_stand_t stand = spf_erweiterung_stand(semantik);
        semantik->rekursion_tiefe += 1;
        w32 erg = sem_anweisung_analysieren_kern(speicher, semantik, knoten, ziel_typ);
        semantik->rekursion_tiefe -= 1;
        if (!eingriffe || !spf_erweiterung_nachher(semantik, knoten, &stand))
        {
            return erg;
        }
    }
}

static w32
sem_anweisung_analysieren_kern(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* ziel_typ)
{
    if (knoten == NULL)
    {
        return false;
    }

    w32 erg = false;
    SYN_anweisung_t* anweisung = knoten->anweisung;

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            sem_ausdruck_analysieren(speicher, semantik, anweisung->ausdruck.ausdruck, NULL);
        } break;

        case AST_KNOTEN_ANWEISUNG_MIT:
        {
            sem_mit_analysieren(speicher, semantik, knoten, false, SEM_MIT_ALLES);
        } break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            SEM_zone_t* block_zone = spf_sem_zone(speicher, bis_text("block"), semantik->zone);
            sem_zone_betreten(speicher, semantik, block_zone);
            {
                for (g32 i = 0; i < bis_feld_anzahl(anweisung->block.anweisungen);)
                {
                    Syn_Anweisung* syn_anweisung = bis_feld_zgr_element(anweisung->block.anweisungen, i);
                    if (syn_anweisung->art == AST_KNOTEN_ANWEISUNG_BEDINGT
                        || syn_anweisung->art == AST_KNOTEN_ANWEISUNG_FEHLER)
                    {
                        // Nur in Ausprägungen: abhängig vom Typ- oder Wertparameter
                        sem_bedingt_ersetzen(speicher, semantik, &anweisung->block.anweisungen, i);
                        continue;
                    }
                    erg = sem_anweisung_analysieren(speicher, semantik, syn_anweisung, ziel_typ) || erg;
                    ++i;
                }
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            Syn_Deklaration* deklaration = anweisung->deklaration.deklaration;
            g32 anzahl_namen = bis_feld_anzahl(deklaration->deklaration->namen);
            for (g32 i = 0; i < anzahl_namen; ++i)
            {
                Syn_Ausdruck* name_knoten = bis_feld_zgr_element(deklaration->deklaration->namen, i);
                BIS_text_t name = SynAusdr_Text(name_knoten).wert;
                sem_deklaration_analysieren(speicher, semantik, name, deklaration);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t weiter_markierung = sem_markierung_neu(speicher, semantik, bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(speicher, semantik, bis_text("raus"));

            Syn_Ausdruck* bed = anweisung->solange.bedingung;
            if (anweisung->solange.muster != NULL)
            {
                sem_ausdruck_analysieren(speicher, semantik, bed, NULL);
                SEM_datentyp_t* m_dt = (Ausdruck_Gültig(bed) && Datentyp_Gültig(bed->datentyp))
                    ? sem_typ_konkretisieren(semantik, bed->datentyp)
                    : NULL;
                SEM_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
                sem_zone_betreten(speicher, semantik, solange_zone);
                {
                    sem_muster_analysieren(speicher, semantik, anweisung->solange.muster, m_dt);
                    BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                    bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                    sem_anweisung_analysieren(speicher, semantik, anweisung->solange.rumpf, ziel_typ);
                    bis_stapel_raus(&semantik->markierungen);
                }
                sem_zone_verlassen(semantik);
            }
            else
            {
                sem_ausdruck_analysieren(speicher, semantik, bed, semantik->typen.bool_typ);
                if (Ausdruck_Gültig(bed) && Datentyp_Gültig(bed->datentyp) &&
                    !sem_wert_ist_bool(speicher, semantik, bed))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, bed->spanne, semantik->typen.bool_typ, bed->datentyp);
                }

                SEM_zone_t* solange_zone = spf_sem_zone(speicher, bis_text("solange"), semantik->zone);
                sem_zone_betreten(speicher, semantik, solange_zone);
                {
                    BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                    bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                    sem_anweisung_analysieren(speicher, semantik, anweisung->solange.rumpf, ziel_typ);
                    bis_stapel_raus(&semantik->markierungen);
                }
                sem_zone_verlassen(semantik);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            BIS_text_t weiter_markierung = sem_markierung_neu(speicher, semantik, bis_text("weiter"));
            BIS_text_t raus_markierung = sem_markierung_neu(speicher, semantik, bis_text("raus"));

            anweisung->für.iter_start_sym = NULL;
            anweisung->für.iter_start_name = bis_text("");
            anweisung->für.iter_typ = NULL;
            anweisung->für.iter_nächstes_sym = NULL;
            anweisung->für.iter_nächstes_name = bis_text("");
            anweisung->für.iter_option_typ = NULL;

            // Bedingung in der aeusseren Zone analysieren, um Elementtyp fuer die Laufvariable zu bestimmen
            SYN_knoten_t* quelle = anweisung->für.bedingung;
            while (quelle != NULL && quelle->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
            {
                quelle = quelle->ausdruck->klammer.ausdruck;
            }
            if (quelle != NULL && quelle->art == AST_KNOTEN_AUSDRUCK_REIHE)
            {
                sem_reihe_analysieren(speicher, semantik, quelle);
                for (SYN_knoten_t* k = anweisung->für.bedingung; k != quelle; k = k->ausdruck->klammer.ausdruck)
                {
                    k->datentyp = quelle->datentyp;
                }
            }
            else
            {
                sem_ausdruck_analysieren(speicher, semantik, anweisung->für.bedingung, NULL);
            }
            SEM_datentyp_t* lauf_dt = semantik->typen.g32;
            // Über Felder, Sichten und Iteratoren läuft ein schreibgeschütztes Element, über Bereiche eine Zahl
            w32 ist_element = false;
            if (quelle != NULL && Datentyp_Gültig(anweisung->für.bedingung->datentyp))
            {
                SEM_datentyp_t* quell_dt = anweisung->für.bedingung->datentyp;
                if (quelle->art == AST_KNOTEN_AUSDRUCK_REIHE)
                {
                    lauf_dt = sem_typ_konkretisieren(semantik, quell_dt);
                }
                else if (quell_dt->art == SPF_DATENTYP_ART_FELD && quell_dt->feld.basis != NULL)
                {
                    lauf_dt = quell_dt->feld.basis;
                    ist_element = true;
                }
                else if (quell_dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
                {
                    // `?T` bei der Definitionsprüfung: erst die Ausprägung kennt die Quelle
                    lauf_dt = quell_dt;
                    ist_element = true;
                }
                else
                {
                    SEM_datentyp_t* ziel_dt = quell_dt;
                    if (ziel_dt->art == SPF_DATENTYP_ART_ZEIGER && !ziel_dt->zeiger.ist_mehrfach &&
                        ziel_dt->zeiger.basis != NULL)
                    {
                        ziel_dt = ziel_dt->zeiger.basis;
                    }

                    SEM_impl_eintrag_t* iter_imp = NULL;
                    SEM_impl_methode_t* nächstes_m = sem_vertrag_methode_nach_name_suchen(
                        speicher, semantik, ziel_dt, bis_text("Iterator"), NULL, false, bis_text("Nächstes"), &iter_imp);
                    SEM_datentyp_t* iter_typ = (nächstes_m != NULL) ? ziel_dt : NULL;
                    SEM_impl_methode_t* start_m = NULL;

                    if (nächstes_m == NULL)
                    {
                        SEM_impl_eintrag_t* start_imp = NULL;
                        start_m = sem_vertrag_methode_nach_name_suchen(
                            speicher, semantik, ziel_dt, bis_text("MitIteration"), NULL, false, bis_text("Iterator"), &start_imp);
                        if (start_m != NULL && start_m->symbol != NULL && start_m->symbol->datentyp != NULL &&
                            Datentyp_Gültig(start_m->symbol->datentyp->routine.rückgabe))
                        {
                            iter_typ = start_m->symbol->datentyp->routine.rückgabe;
                            nächstes_m = sem_vertrag_methode_nach_name_suchen(
                                speicher, semantik, iter_typ, bis_text("Iterator"), NULL, false, bis_text("Nächstes"), &iter_imp);
                        }
                    }

                    w32 iter_ok = false;
                    if (nächstes_m != NULL && nächstes_m->symbol != NULL && nächstes_m->symbol->datentyp != NULL &&
                        Datentyp_Gültig(nächstes_m->symbol->datentyp->routine.rückgabe))
                    {
                        SEM_datentyp_t* opt_dt = nächstes_m->symbol->datentyp->routine.rückgabe;
                        if (opt_dt->art == SPF_DATENTYP_ART_VARIANTE && bis_feld_anzahl(opt_dt->variante.einträge) == 2)
                        {
                            SEM_datentyp_variante_eintrag_t* e0 = bis_feld_zgr_element(opt_dt->variante.einträge, 0);
                            SEM_datentyp_variante_eintrag_t* e1 = bis_feld_zgr_element(opt_dt->variante.einträge, 1);
                            if (bis_text_ist_gleich(e0->name, bis_text("Nichts")) &&
                                e0->art == SYN_VARIANTE_EINTRAG_EINHEIT && e0->tag == 0 &&
                                bis_text_ist_gleich(e1->name, bis_text("Etwas")) &&
                                e1->art == SYN_VARIANTE_EINTRAG_EINZEL && e1->tag == 1 &&
                                Datentyp_Gültig(e1->einzel_typ))
                            {
                                if (start_m != NULL)
                                {
                                    anweisung->für.iter_start_sym = start_m->symbol;
                                    anweisung->für.iter_start_name = start_m->ir_name;
                                }
                                anweisung->für.iter_typ = iter_typ;
                                anweisung->für.iter_nächstes_sym = nächstes_m->symbol;
                                anweisung->für.iter_nächstes_name = nächstes_m->ir_name;
                                anweisung->für.iter_option_typ = opt_dt;
                                lauf_dt = e1->einzel_typ;
                                ist_element = true;
                                iter_ok = true;
                            }
                        }
                    }

                    if (!iter_ok)
                    {
                        lauf_dt = semantik->typen.ungültig;
                        spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, anweisung->für.bedingung->spanne,
                            spf_fehler(speicher,
                                bis_text(sem_datentyp_ist_ganzzahl(quell_dt)
                                    ? "»für« läuft nicht über eine Zahl; für 0 bis n - 1 steht der Bereich 0..n."
                                    : "»für« braucht einen Bereich (a..b), ein Feld, eine Sicht oder einen Iterator."),
                                SPF_FEHLER_KENNUNG_UNGÜLTIGER_BEREICH_ANWEISUNG));
                    }
                }
            }

            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("für"), semantik->zone));
            {
                if (anweisung->für.index != NULL)
                {
                    if (anweisung->für.index->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_erwartet(
                            speicher, semantik->diagnostik, anweisung->für.index->spanne);
                    }
                    else
                    {
                        BIS_text_t index_name = anweisung->für.index->ausdruck->bezeichner.wert;
                        SEM_symbol_t index_sym = sem_symbol_datentyp(
                            speicher, anweisung->für.index->spanne, ist_element ? SYM_KONSTANTE : SYM_VARIABLE,
                            SYM_BEHANDELT, index_name, lauf_dt);
                        index_sym.ist_laufelement = ist_element;
                        SEM_symbol_t* reg = sem_registrieren_symbol(
                            speicher, semantik, semantik->zone, index_name, &index_sym);
                        if (!reg)
                        {
                            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                                speicher, semantik->diagnostik, knoten->spanne, index_name);
                        }
                        anweisung->für.index->symbol = reg;
                        anweisung->für.index->datentyp = lauf_dt;
                        anweisung->für.laufsymbol = reg;
                    }
                }
                else
                {
                    BIS_text_t index_name = bis_text("es");
                    SEM_symbol_t index_sym = sem_symbol_datentyp(
                        speicher, knoten->spanne, ist_element ? SYM_KONSTANTE : SYM_VARIABLE, SYM_BEHANDELT,
                        index_name, lauf_dt);
                    index_sym.ist_implizit = true;
                    index_sym.ist_laufelement = ist_element;
                    anweisung->für.laufsymbol =
                        sem_registrieren_symbol(speicher, semantik, semantik->zone, index_name, &index_sym);
                }

                BIS_paar_text_t paar = bis_paar_text(weiter_markierung, raus_markierung);
                bis_stapel_rein(speicher, &semantik->markierungen, &paar);
                sem_anweisung_analysieren(speicher, semantik, anweisung->für.rumpf, ziel_typ);
                bis_stapel_raus(&semantik->markierungen);
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        {
            if (semantik->markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }
            (void)bis_stapel_schauen(&semantik->markierungen);
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
        {
            if (semantik->markierungen.anzahl_elemente == 0)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }
            (void)bis_stapel_schauen(&semantik->markierungen);
        } break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            SEM_datentyp_t* r_typ = semantik->aktuelle_routine_typ;
            if (ziel_typ == NULL && r_typ == NULL)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }

            g32 erw_anz = (r_typ != NULL) ? bis_feld_anzahl(r_typ->routine.rückgaben) : 0;
            BIS_feld_t einträge = anweisung->res.einträge;
            g32 e_anz = bis_feld_anzahl(einträge);
            anweisung->res.weiterreichen = 0;

            // Fall 1: Nacktes `ergo.` (gültig bei EINHEIT oder wenn jede Rückgabe einen Standardwert hat)
            if (e_anz == 0 && !Ausdruck_Gültig(anweisung->res.ausdruck))
            {
                if (erw_anz > 0)
                {
                    SEM_datentyp_t* z0 = *(SEM_datentyp_t**)bis_feld_zgr_element(r_typ->routine.rückgaben, 0);
                    if (Datentyp_Gültig(z0) && z0->art != SPF_DATENTYP_ART_EINHEIT)
                    {
                        if (sem_rückgabe_hat_standards(r_typ))
                        {
                            sem_ergo_auslassen_melden(speicher, semantik, r_typ, einträge, 0, 0, knoten->spanne);
                        }
                        else
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                                speicher, semantik->diagnostik, knoten->spanne, z0, semantik->typen.einheit);
                        }
                    }
                }
                else if (erw_anz == 0 && Datentyp_Gültig(ziel_typ) && ziel_typ->art != SPF_DATENTYP_ART_EINHEIT)
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, knoten->spanne, ziel_typ, semantik->typen.einheit);
                }
                erg = true;
                break;
            }

            // Fall 2: Benamte Rueckgabe `ergo a = 10; b = 20.`
            w32 hat_benamt = false;
            w32 hat_positional = false;
            for (g32 i = 0; i < e_anz; ++i)
            {
                SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, i);
                if (e->ist_benamt) hat_benamt = true;
                else hat_positional = true;
            }

            if (hat_benamt)
            {
                if (hat_positional)
                {
                    spf_diagnostik_melden_fehler_alle_benamt(speicher, semantik->diagnostik, knoten->spanne);
                }
                for (g32 i = 0; i < e_anz; ++i)
                {
                    SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, i);
                    if (!e->ist_benamt) continue;
                    g32 gefunden = -1;
                    for (g32 r = 0; r < erw_anz; ++r)
                    {
                        BIS_text_t rn = *(BIS_text_t*)bis_feld_zgr_element(r_typ->routine.rückgabe_namen, r);
                        if (rn.größe > 0 && bis_text_ist_gleich(rn, e->name))
                        {
                            gefunden = r;
                            break;
                        }
                    }
                    if (gefunden < 0)
                    {
                        spf_diagnostik_melden_fehler_unbekannter_bezeichner(
                            speicher, semantik->diagnostik, e->spanne, e->name);
                        continue;
                    }
                    SEM_datentyp_t* slot_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_typ->routine.rückgaben, gefunden);
                    sem_verweis_rückgabe(semantik, r_typ, gefunden, e->spanne);
                    sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, slot_dt);
                    if (Datentyp_Gültig(slot_dt) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                        !sem_wert_passt(speicher, semantik, slot_dt, e->ausdruck))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, e->ausdruck->spanne, slot_dt, e->ausdruck->datentyp);
                    }
                }
                sem_ergo_auslassen_melden(speicher, semantik, r_typ, einträge, 1, 0, knoten->spanne);
                erg = true;
                break;
            }

            // Fall 3: Positionale Mehrfach-Rueckgabe `ergo a; b.`; hinten dürfen Rückgaben mit Standardwert fehlen.
            // Ein einzelner Aufruf mit mehreren Werten (`ergo F().`) reicht alle weiter.
            if (e_anz > 1 || erw_anz > 1)
            {
                w32 einzeln = e_anz == 1 && erw_anz > 1;
                if (einzeln)
                {
                    SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, 0);
                    SEM_datentyp_t* slot_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_typ->routine.rückgaben, 0);
                    sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, slot_dt);
                    SEM_datentyp_t* aufruf_dt = NULL;
                    g32 werte = sem_aufruf_werte(e->ausdruck, &aufruf_dt);
                    if (werte >= 2)
                    {
                        sem_ergo_weiterreichen(speicher, semantik, r_typ, einträge, aufruf_dt, werte, e->ausdruck->spanne);
                        anweisung->res.weiterreichen = werte <= erw_anz ? werte : 0;
                        erg = true;
                        break;
                    }
                }
                if (e_anz > erw_anz)
                {
                    spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                        speicher, semantik->diagnostik, knoten->spanne, knoten);
                }
                else
                {
                    sem_ergo_auslassen_melden(speicher, semantik, r_typ, einträge, 2, e_anz, knoten->spanne);
                }
                g32 min_anz = e_anz < erw_anz ? e_anz : erw_anz;
                for (g32 i = 0; i < min_anz; ++i)
                {
                    SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, i);
                    SEM_datentyp_t* slot_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(r_typ->routine.rückgaben, i);
                    if (!einzeln)
                    {
                        sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, slot_dt);
                    }
                    if (Datentyp_Gültig(slot_dt) && Datentyp_Gültig(e->ausdruck->datentyp) &&
                        !sem_wert_passt(speicher, semantik, slot_dt, e->ausdruck))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, e->ausdruck->spanne, slot_dt, e->ausdruck->datentyp);
                    }
                }
                erg = true;
                break;
            }

            // Fall 4: Klassische Einzel-Rueckgabe `ergo x.`
            Syn_Ausdruck* ausdruck = anweisung->res.ausdruck;
            if (r_typ != NULL && r_typ == semantik->lambda_ohne_rückgabe && Ausdruck_Gültig(ausdruck))
            {
                sem_ausdruck_analysieren(speicher, semantik, ausdruck, NULL);
                if (Datentyp_Gültig(ausdruck->datentyp) && ausdruck->datentyp->art != SPF_DATENTYP_ART_EINHEIT)
                {
                    spf_diagnostik_melden_fehler_routinenwert(speicher, semantik->diagnostik, ausdruck->spanne,
                        bis_text("Der Rückgabetyp des Lambdas steht hier nicht fest: »-> Typ« hinter die Parameter schreiben."));
                }
            }
            else if (Ausdruck_Gültig(ausdruck))
            {
                sem_ausdruck_analysieren(speicher, semantik, ausdruck, ziel_typ);
                if (Datentyp_Gültig(ausdruck->datentyp) &&
                    !sem_wert_passt(speicher, semantik, ziel_typ, ausdruck))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, ausdruck->spanne, ziel_typ, ausdruck->datentyp);
                }
            }
            else if (Datentyp_Gültig(ziel_typ) && ziel_typ->art != SPF_DATENTYP_ART_EINHEIT)
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, knoten->spanne, ziel_typ, semantik->typen.einheit);
            }

            erg = true;
        } break;

        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
        {
            Syn_Ausdruck* rhs = anweisung->mehrfach_bindung.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, rhs, NULL);

            SEM_datentyp_t* callee_dt = NULL;
            w32 ist_oder_ergo = false;
            if (rhs != NULL && rhs->art == AST_KNOTEN_AUSDRUCK_AUFRUF &&
                rhs->ausdruck->aufruf.basis != NULL &&
                Datentyp_Gültig(rhs->ausdruck->aufruf.basis->datentyp) &&
                rhs->ausdruck->aufruf.basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE)
            {
                callee_dt = rhs->ausdruck->aufruf.basis->datentyp;
            }
            else if (rhs != NULL && rhs->art == AST_KNOTEN_AUSDRUCK_ODER_ERGO &&
                     rhs->ausdruck->oder_ergo.ausdruck != NULL &&
                     rhs->ausdruck->oder_ergo.ausdruck->art == AST_KNOTEN_AUSDRUCK_AUFRUF &&
                     rhs->ausdruck->oder_ergo.ausdruck->ausdruck->aufruf.basis != NULL &&
                     Datentyp_Gültig(rhs->ausdruck->oder_ergo.ausdruck->ausdruck->aufruf.basis->datentyp) &&
                     rhs->ausdruck->oder_ergo.ausdruck->ausdruck->aufruf.basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE)
            {
                callee_dt = rhs->ausdruck->oder_ergo.ausdruck->ausdruck->aufruf.basis->datentyp;
                ist_oder_ergo = true;
            }

            if (callee_dt == NULL)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                    speicher, semantik->diagnostik, rhs != NULL ? rhs->spanne : knoten->spanne, rhs);
                break;
            }

            g32 geliefert_anz = bis_feld_anzahl(callee_dt->routine.rückgaben) - (ist_oder_ergo ? 1 : 0);
            g32 ziele_anz = bis_feld_anzahl(anweisung->mehrfach_bindung.ziele);
            if (ziele_anz != geliefert_anz)
            {
                spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                    speicher, semantik->diagnostik, knoten->spanne, knoten);
                break;
            }

            sem_bindung_automatisch_auflösen(speicher, semantik, knoten);

            // Erst alle Zuweisungen: `x =; x |= F().` meint links die Variable, die es vorher schon gab
            for (g32 n = 0; n < 2 * ziele_anz; ++n)
            {
                g32 i = n % ziele_anz;
                SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(anweisung->mehrfach_bindung.ziele, i);
                SEM_datentyp_t* q_dt = *(SEM_datentyp_t**)bis_feld_zgr_element(callee_dt->routine.rückgaben, i);
                if (ziel->ist_deklaration != (n >= ziele_anz))
                {
                    continue;
                }
                if (ziel->ist_platzhalter)
                {
                    ziel->datentyp = q_dt;
                    continue;
                }

                if (ziel->ort != NULL)
                {
                    sem_bindung_ort_analysieren(speicher, semantik, ziel, q_dt);
                }
                else if (ziel->ist_deklaration)
                {
                    SEM_datentyp_t* ziel_dt = q_dt;
                    if (Spezifizierung_Gültig(ziel->spezifizierung))
                    {
                        ziel_dt = sem_spezifizierung_analysieren(speicher, semantik, ziel->spezifizierung);
                        if (Datentyp_Gültig(ziel_dt) && Datentyp_Gültig(q_dt) &&
                            !sem_datentypen_kompatibel(ziel_dt, q_dt, false))
                        {
                            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                                speicher, semantik->diagnostik, ziel->spanne, ziel_dt, q_dt);
                        }
                    }
                    if (anweisung->mehrfach_bindung.ist_global)
                    {
                        ziel->symbol->datentyp = ziel_dt; // schon registriert
                        ziel->datentyp = ziel_dt;
                        continue;
                    }
                    SEM_symbol_t sym = sem_symbol_datentyp(
                        speicher, ziel->spanne, SYM_VARIABLE, SYM_BEHANDELT, ziel->name, ziel_dt);
                    SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, sym.name, &sym);
                    if (reg == NULL)
                    {
                        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                            speicher, semantik->diagnostik, ziel->spanne, ziel->name);
                    }
                    ziel->symbol = reg;
                    ziel->datentyp = ziel_dt;
                }
                else
                {
                    if (sem_lambda_einfang_melden(speicher, semantik, ziel->spanne, ziel->name))
                    {
                        continue;
                    }
                    SEM_symbol_t* vorh = sem_bezeichner_analysieren(speicher, semantik, ziel->name);
                    if (!Symbol_Gültig(vorh))
                    {
                        spf_diagnostik_melden_fehler_unbekannter_bezeichner(
                            speicher, semantik->diagnostik, ziel->spanne, ziel->name);
                        sem_korrektur_name(speicher, semantik, semantik->zone, ziel->name, false);
                        continue;
                    }
                    if (vorh->mit_basis != NULL)
                    {
                        // Mit `mit p.` meint `x` das Feld `p/x`; die Analyse schreibt den Namen dahin um
                        ziel->ort = syn_ausdruck_bezeichner(speicher, ziel->spanne, ziel->name);
                        sem_bindung_ort_analysieren(speicher, semantik, ziel, q_dt);
                        continue;
                    }
                    if (vorh->art != SYM_VARIABLE)
                    {
                        spf_diagnostik_melden_fehler_ungültiger_ausdruck(
                            speicher, semantik->diagnostik, ziel->spanne, knoten);
                        continue;
                    }
                    if (Datentyp_Gültig(vorh->datentyp) && Datentyp_Gültig(q_dt) &&
                        !sem_datentypen_kompatibel(vorh->datentyp, q_dt, false))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, ziel->spanne, vorh->datentyp, q_dt);
                    }
                    sem_verweis(semantik, ziel->spanne, vorh);
                    ziel->symbol = vorh;
                    ziel->datentyp = vorh->datentyp;
                }
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WERT:
        {
            SEM_weiche_kontext_t* ctx = semantik->weiche_kontext;
            if (ctx == NULL)
            {
                spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne);
                return false;
            }

            Syn_Ausdruck* ausdruck = anweisung->wert.ausdruck;
            SEM_datentyp_t* erw = ctx->erwarteter_typ != NULL ? ctx->erwarteter_typ : ctx->ermittelter_typ;
            sem_ausdruck_analysieren(speicher, semantik, ausdruck, erw);
            if (Ausdruck_Gültig(ausdruck) && Datentyp_Gültig(ausdruck->datentyp))
            {
                if (ctx->ermittelter_typ == NULL)
                {
                    ctx->ermittelter_typ = ctx->erwarteter_typ != NULL &&
                        sem_datentypen_kompatibel(ctx->erwarteter_typ, ausdruck->datentyp, false)
                        ? ctx->erwarteter_typ
                        : sem_typ_konkretisieren(semantik, ausdruck->datentyp);
                }
                else if (!sem_datentypen_kompatibel(ctx->ermittelter_typ, ausdruck->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, ausdruck->spanne, ctx->ermittelter_typ, ausdruck->datentyp);
                }
                ctx->hat_wert = true;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            Syn_Ausdruck* bedingung = anweisung->wenn.bedingung;
            SEM_datentyp_t* muster_dt = NULL;
            if (anweisung->wenn.muster != NULL)
            {
                sem_ausdruck_analysieren(speicher, semantik, bedingung, NULL);
                if (Ausdruck_Gültig(bedingung) && Datentyp_Gültig(bedingung->datentyp))
                {
                    muster_dt = sem_typ_konkretisieren(semantik, bedingung->datentyp);
                }
            }
            else
            {
                sem_ausdruck_analysieren(speicher, semantik, bedingung, semantik->typen.bool_typ);
                if (Ausdruck_Gültig(bedingung) && Datentyp_Gültig(bedingung->datentyp) &&
                    !sem_wert_ist_bool(speicher, semantik, bedingung))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, bedingung->spanne, semantik->typen.bool_typ, bedingung->datentyp);
                }
            }

            w32 dann_erg = false;
            sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("wenn"), semantik->zone));
            {
                if (anweisung->wenn.muster != NULL)
                {
                    sem_muster_analysieren(speicher, semantik, anweisung->wenn.muster, muster_dt);
                }
                dann_erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.rumpf, ziel_typ);
            }
            sem_zone_verlassen(semantik);

            if (Anweisung_Gültig(anweisung->wenn.alternative))
            {
                w32 sonst_erg = false;
                sem_zone_betreten(speicher, semantik, spf_sem_zone(speicher, bis_text("sonst"), semantik->zone));
                {
                    // `sonst wenn` setzt die Kette fort und verschachtelt nicht
                    w32 kette = anweisung->wenn.alternative->art == AST_KNOTEN_ANWEISUNG_WENN &&
                        semantik->sonst_wenn_tiefe < SEM_MAX_SONST_WENN;
                    semantik->sonst_wenn_tiefe += kette ? 1 : 0;
                    semantik->rekursion_tiefe -= kette ? 1 : 0;
                    sonst_erg = sem_anweisung_analysieren(speicher, semantik, anweisung->wenn.alternative, ziel_typ);
                    semantik->rekursion_tiefe += kette ? 1 : 0;
                    semantik->sonst_wenn_tiefe -= kette ? 1 : 0;
                }
                sem_zone_verlassen(semantik);
                erg = dann_erg && sonst_erg;
            }
            else
            {
                // Ohne sonst-Zweig ist nicht garantiert, dass der Pfad zurueckgibt
                // Ausnahme: synthetisches `sonst` hat `wahr` als Bedingung
                w32 ist_unbedingt_wahr = (anweisung->wenn.muster == NULL &&
                                          bedingung != NULL &&
                                          bedingung->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                                          bedingung->symbol == semantik->typen.symbol_wahr);
                erg = ist_unbedingt_wahr ? dann_erg : false;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            w32 alle_geben_zurück = false;
            sem_weiche_analysieren(
                speicher, semantik, knoten->spanne,
                anweisung->weiche.ausdruck, anweisung->weiche.muster,
                NULL, false, ziel_typ, &alle_geben_zurück);
            erg = alle_geben_zurück;
        } break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            Syn_Ausdruck* links = anweisung->zuweisung.links;
            Syn_Ausdruck* rechts = anweisung->zuweisung.rechts;

            sem_ausdruck_analysieren(speicher, semantik, links, NULL);
            SEM_datentyp_t* erwartet = NULL;

            if (links->datentyp != NULL && links->datentyp->art == SPF_DATENTYP_ART_BÜNDEL &&
                anweisung->zuweisung.op != NULL && anweisung->zuweisung.op->art != SPF_GLIED_ZUWEISUNG)
            {
                sem_zuweisungsziel_prüfen(speicher, semantik, links);
                sem_bündel_rechenzuweisung_analysieren(speicher, semantik, knoten);
                break;
            }

            if (Datentyp_Gültig(links->datentyp) &&
                (links->datentyp->art == SPF_DATENTYP_ART_SCHABLONE ||
                 links->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG ||
                 links->datentyp->art == SPF_DATENTYP_ART_VARIANTE) &&
                anweisung->zuweisung.op != NULL && anweisung->zuweisung.op->art != SPF_GLIED_ZUWEISUNG)
            {
                // `a += b` ruft den überladenen Operator (sss-59j)
                if (!sem_zusammengesetzte_zuweisung_umschreiben(speicher, semantik, knoten))
                {
                    break;
                }
                rechts = anweisung->zuweisung.rechts;
            }

            if (Datentyp_Gültig(links->datentyp))
            {
                erwartet = links->datentyp;
                sem_datentyp_abschließen(speicher, semantik, erwartet->symbol, erwartet, false);

                sem_zuweisungsziel_prüfen(speicher, semantik, links);
            }
            else if (links->datentyp == NULL)
            {
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                    speicher, semantik->diagnostik, links->spanne, links);
            }

            sem_ausdruck_analysieren(speicher, semantik, rechts, erwartet);
            if (Datentyp_Gültig(rechts->datentyp))
            {
                sem_datentyp_abschließen(speicher, semantik, rechts->datentyp->symbol, rechts->datentyp, false);
            }
            else if (rechts->datentyp == NULL)
            {
                spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                    speicher, semantik->diagnostik, rechts->spanne, rechts);
            }

            if (Datentyp_Gültig(links->datentyp) && Datentyp_Gültig(rechts->datentyp))
            {
                if (anweisung->zuweisung.op != NULL &&
                    anweisung->zuweisung.op->art != SPF_GLIED_ZUWEISUNG &&
                    !sem_datentyp_ist_arithmetisch(links->datentyp))
                {
                    spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(
                        speicher, semantik->diagnostik, links->spanne);
                }

                if (links->datentyp->art == SPF_DATENTYP_ART_ZEIGER &&
                    links->datentyp->zeiger.basis != NULL &&
                    links->datentyp->zeiger.basis->art != SPF_DATENTYP_ART_EINHEIT &&
                    rechts->symbol == semantik->typen.symbol_nichts)
                {
                    spf_diagnostik_melden_fehler_speicher_sicherheit(
                        speicher, semantik->diagnostik, rechts->spanne,
                        bis_text("nichts darf keinem Non-Null-Zeiger zugewiesen werden; verwende Option[*T]."));
                }
                else if (!sem_wert_passt(speicher, semantik, links->datentyp, rechts))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, rechts->spanne, links->datentyp, rechts->datentyp);
                }
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_ANNAHME:
        {
            Syn_Ausdruck* bed = anweisung->annahme.bedingung;
            sem_ausdruck_analysieren(speicher, semantik, bed, semantik->typen.bool_typ);
            if (Ausdruck_Gültig(bed) && Datentyp_Gültig(bed->datentyp) &&
                !sem_wert_ist_bool(speicher, semantik, bed))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, bed->spanne, semantik->typen.bool_typ, bed->datentyp);
            }
            // Ob ein Aufruf darin schreibt, zeigen erst die fertigen Rümpfe (sem_annahmen_prüfen)
            SEM_annahme_t annahme = { .bedingung = bed, .ist_definition = semantik->in_definitionsprüfung > 0 };
            bis_feld_zgr_hinzufügen(speicher, &semantik->annahmen, &annahme);
        } break;

        case AST_KNOTEN_ANWEISUNG_UNERREICHBAR:
        {
            erg = true;
        } break;

        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
        {
            SEM_datentyp_t* u_dt = semantik->umgebung_typ;
            Syn_Ausdruck* expr = anweisung->schiebe_umgebung.ausdruck;
            if (u_dt == NULL)
            {
                spf_diagnostik_melden_fehler_speicher_sicherheit(
                    speicher, semantik->diagnostik, knoten->spanne,
                    bis_text("Umgebung-Typ ist nicht verfügbar."));
            }
            else if (anweisung->schiebe_umgebung.ist_einzelfeld)
            {
                SEM_symbol_t* fsym = (u_dt->symbol != NULL && u_dt->symbol->zone != NULL)
                    ? spf_sem_zone_symbol_suchen(u_dt->symbol->zone, anweisung->schiebe_umgebung.feld_name, false)
                    : NULL;
                if (!Symbol_Gültig(fsym))
                {
                    spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(
                        speicher, semantik->diagnostik, knoten->spanne,
                        semantik->umgebung_typ_symbol, anweisung->schiebe_umgebung.feld_name);
                }
                else
                {
                    sem_verweis(semantik, knoten->spanne, fsym);
                    g32 felder = bis_feld_anzahl(u_dt->schablone.eigenschaften);
                    for (g32 i = 0; i < felder; ++i)
                    {
                        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(u_dt->schablone.eigenschaften, i);
                        if (bis_text_ist_gleich(e->name, anweisung->schiebe_umgebung.feld_name))
                        {
                            anweisung->schiebe_umgebung.feld_typ = e->datentyp;
                            anweisung->schiebe_umgebung.feld_versatz = e->versatz;
                        }
                    }
                    sem_ausdruck_analysieren(speicher, semantik, expr, fsym->datentyp);
                    if (Datentyp_Gültig(fsym->datentyp) && Datentyp_Gültig(expr->datentyp) &&
                        !sem_wert_passt(speicher, semantik, fsym->datentyp, expr))
                    {
                        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                            speicher, semantik->diagnostik, expr->spanne, fsym->datentyp, expr->datentyp);
                    }
                }
            }
            else
            {
                sem_ausdruck_analysieren(speicher, semantik, expr, u_dt);
                if (Datentyp_Gültig(expr->datentyp) &&
                    !sem_datentypen_kompatibel(u_dt, expr->datentyp, false))
                {
                    spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                        speicher, semantik->diagnostik, expr->spanne, u_dt, expr->datentyp);
                }
            }

            SEM_zone_t* su_zone = spf_sem_zone(speicher, bis_text("schiebe_umgebung"), semantik->zone);
            sem_zone_betreten(speicher, semantik, su_zone);
            {
                erg = sem_anweisung_analysieren(speicher, semantik, anweisung->schiebe_umgebung.rumpf, ziel_typ);
            }
            sem_zone_verlassen(semantik);
        } break;

        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
        {
            erg = sem_mit_rahmen_analysieren(speicher, semantik, knoten, ziel_typ);
        } break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            sem_anweisung_analysieren(speicher, semantik, anweisung->final.anweisung, NULL);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            SYN_knoten_t* wert = anweisung->ausgabe.ausdruck;
            sem_ausdruck_analysieren(speicher, semantik, wert, NULL);
            SEM_datentyp_t* dt = wert->datentyp;
            if (anweisung->ausgabe.art == SYN_AUSGABE_WERT || !Datentyp_Gültig(dt))
            {
                break;
            }
            w32 passt = anweisung->ausgabe.art == SYN_AUSGABE_ROH
                ? (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl == -1 &&
                   dt->feld.basis != NULL && dt->feld.basis->größe == 1)
                : (dt->art == SPF_DATENTYP_ART_SCHABLONE && dt->größe >= 32 + 512);
            if (!passt)
            {
                spf_diagnostik_melden_fehler_variadisch(
                    speicher, semantik->diagnostik, wert->spanne,
                    bis_text("#roh_ausgabe erwartet []N8, #dezimal_bytes den Dezimalpuffer aus std/ea.sss."));
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        {
            if (semantik->marken_aktiv)
            {
                bis_feld_zgr_hinzufügen(speicher, &semantik->marken_sprünge, &knoten);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        {
            if (semantik->marken_aktiv)
            {
                bis_feld_zgr_hinzufügen(speicher, &semantik->marken_deklariert, &knoten);
                sem_verweis_auf(semantik, knoten->anweisung->markierung.markierung, knoten->spanne, knoten->spanne,
                    SPF_NAME_MARKE, NULL);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_IMPORT:
        case AST_KNOTEN_ANWEISUNG_LADE:
        {
            // Keine weitere Typpruefung erforderlich
        } break;

        default:
        {
            if (!knoten->fehler_gemeldet)
            {
                spf_diagnostik_melden_fehler_unbekannte_anweisung(
                    speicher, semantik->diagnostik, knoten->spanne, knoten);
            }
        } break;
    }

    return erg;
}
/* }}} */

void
sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname)
{
    SPF_modul_t* modul = spf_modul_importieren(schöpfer, semantik, dateiname, NULL, spf_spanne());
    sem_import_symbole_übernehmen(schöpfer->pspeicher, semantik, modul);
}

SEM_symbol_t*
sem_registrieren_symbol(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_zone_t* zone,
    BIS_text_t name,
    SEM_symbol_t* symbol)
{
    if (zone == NULL)
    {
        return sem_symbol_ungültig(speicher, spf_spanne(), 0);
    }

    // Eine Routine in einem lokalen `fremd`-Bereich ist es nicht selbst: Wer den Bereich sieht, sieht auch sie
    if (symbol->knoten != NULL && symbol->knoten->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION
        && symbol->knoten->deklaration != NULL && symbol->knoten->deklaration->ist_lokal
        && (symbol->art == SYM_MODUL || !symbol->knoten->deklaration->ist_fremd_bereich))
    {
        symbol->ist_lokal = true;
    }
    SEM_symbol_t* erg = spf_sem_zone_symbol_registrieren(speicher, zone, name, symbol);
    // Jede Registrierung ist eine Deklaration; »mit«-Namen sind nur Zweitnamen
    if (semantik != NULL && erg != NULL && !erg->ist_mit_alias && !erg->ist_implizit)
    {
        sem_verweis(semantik, sem_symbol_anker(erg), erg);
    }
    return erg;
}

static g32
sem_verweis_art(const SEM_symbol_t* symbol)
{
    if (symbol->ist_parameter)
    {
        return SPF_NAME_PARAMETER;
    }
    switch (symbol->art)
    {
        case SYM_VARIABLE:   return SPF_NAME_VARIABLE;
        case SYM_KONSTANTE:  return SPF_NAME_KONSTANTE;
        case SYM_ROUTINE:    return SPF_NAME_ROUTINE;
        case SYM_DATENTYP:   return SPF_NAME_TYP;
        case SYM_MODUL:      return SPF_NAME_MODUL;
        case SYM_BIBLIOTHEK: return SPF_NAME_BIBLIOTHEK;
        default:             return SPF_NAME_UNBEKANNT;
    }
}

// Nennt ein Programm `panik_steuerung`, rufen seine Panikstellen die Steuerung; nennt es `Stapelverlauf`, bekommen seine
// Aufrufe eine Rufstelle (spf/senker.c)
static void
sem_panik_benutzung_merken(SEM_t* semantik, BIS_text_t name, SPF_spanne_t anker)
{
    if (semantik == NULL || semantik->umgebung_plan == NULL)
    {
        return;
    }
    w32* merker = bis_text_ist_gleich(name, bis_text("panik_steuerung")) ? &semantik->umgebung_plan->panik_benutzt
        : bis_text_ist_gleich(name, bis_text("Stapelverlauf")) ? &semantik->umgebung_plan->verlauf_benutzt : NULL;
    if (merker != NULL && !*merker && !spf_syn_pfad_ist_mitgeliefert(spf_stelle_datei(&anker.von)))
    {
        *merker = true;
    }
}

// Wo die Deklaration steht. Kommt sie aus der Vorlage einer Erweiterung, gibt es sie so im Quelltext nicht, den Namen aber
// vielleicht doch: `$1 || …` setzt einen geschriebenen ein
SPF_spanne_t
sem_symbol_anker(const SEM_symbol_t* symbol)
{
    const SYN_knoten_t* k = symbol->spanne.von.erzeugt ? symbol->knoten : NULL;
    if (k != NULL && k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION && k->anweisung != NULL)
    {
        k = k->anweisung->deklaration.deklaration;
    }
    if (k != NULL && k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && k->deklaration != NULL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(k->deklaration->namen); ++i)
        {
            const SYN_knoten_t* nk = bis_feld_zgr_element(k->deklaration->namen, i);
            if (nk != NULL && nk->ausdruck != NULL && bis_text_ist_gleich(nk->ausdruck->bezeichner.wert, symbol->name))
            {
                return nk->spanne;
            }
        }
    }
    return symbol->spanne;
}

void
sem_verweis(SEM_t* semantik, SPF_spanne_t anker, const SEM_symbol_t* symbol)
{
    if (Symbol_Gültig(symbol))
    {
        sem_panik_benutzung_merken(semantik, symbol->name, anker);
    }
    if (semantik == NULL || semantik->verzeichnis == NULL || !Symbol_Gültig(symbol))
    {
        return;
    }
    SPF_spanne_t dekl_anker = sem_symbol_anker(symbol);
    if (symbol->ist_implizit || bis_text_ist_gleich(symbol->name, bis_text(SCHLÜSSELWORT_EGO_TYP)))
    {
        dekl_anker = spf_spanne();
    }
    spf_verzeichnis_melden(
        semantik->verzeichnis, symbol->name, anker, dekl_anker, sem_verweis_art(symbol), symbol->datentyp);
}

void
sem_verweis_glied(SEM_t* semantik, const SEM_datentyp_t* datentyp, BIS_text_t name, SPF_spanne_t anker)
{
    if (semantik == NULL || datentyp == NULL || datentyp->symbol == NULL || datentyp->symbol->zone == NULL)
    {
        return;
    }
    sem_verweis(semantik, anker, spf_sem_zone_symbol_suchen(datentyp->symbol->zone, name, false));
}

// Hat die Rückgabe `index` einen Standardwert?
static w32
sem_rückgabe_hat_standard(const SEM_datentyp_t* routine_typ, g32 index)
{
    return index < bis_feld_anzahl(routine_typ->routine.rückgabe_standards) &&
        *(SYN_knoten_t**)bis_feld_zgr_element(routine_typ->routine.rückgabe_standards, index) != NULL;
}

static w32
sem_rückgabe_hat_standards(const SEM_datentyp_t* routine_typ)
{
    for (g32 i = 0; i < bis_feld_anzahl(routine_typ->routine.rückgaben); ++i)
    {
        if (sem_rückgabe_hat_standard(routine_typ, i))
        {
            return true;
        }
    }
    return false;
}

static w32
sem_rückgabe_alle_standards(const SEM_datentyp_t* routine_typ)
{
    g32 n = bis_feld_anzahl(routine_typ->routine.rückgaben);
    for (g32 i = 0; i < n; ++i)
    {
        if (!sem_rückgabe_hat_standard(routine_typ, i))
        {
            return false;
        }
    }
    return n > 0;
}

// `ergo` nennt nicht jede Rückgabe: Die ausgelassenen brauchen einen Standardwert.
// `modus`: 0/1 `ergo.` und `ergo name = …` (nach Namen), 2 positional (die ersten `werte` Rückgaben sind belegt)
static void
sem_ergo_auslassen_melden(BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_t* routine_typ,
    BIS_feld_t einträge, g32 modus, g32 werte, SPF_spanne_t spanne)
{
    g32 n = bis_feld_anzahl(routine_typ->routine.rückgaben);
    g32 e_anz = bis_feld_anzahl(einträge);
    for (g32 r = 0; r < n; ++r)
    {
        BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(routine_typ->routine.rückgabe_namen, r);
        w32 genannt = false;
        if (modus == 2)
        {
            genannt = r < werte;
        }
        for (g32 i = 0; modus != 2 && i < e_anz && !genannt; ++i)
        {
            SYN_ergo_eintrag_t* e = bis_feld_zgr_element(einträge, i);
            genannt = e->ist_benamt && name.größe > 0 && bis_text_ist_gleich(name, e->name);
        }
        if (genannt || sem_rückgabe_hat_standard(routine_typ, r))
        {
            continue;
        }
        char nummer[32];
        snprintf(nummer, sizeof(nummer), "Nr. %d", r + 1);
        BIS_text_t bezeichnung = name.größe > 0 ? name : bis_text(nummer);
        char text[256];
        snprintf(text, sizeof(text), "»ergo« lässt die Rückgabe »%.*s« aus, sie hat keinen Standardwert.",
            (int)bezeichnung.größe, bezeichnung.daten);
        char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
        memcpy(kopie, text, strlen(text) + 1);
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text(kopie));
    }
}

// So viele Werte liefert der Ausdruck als Aufruf mit mehreren Rückgaben (auch in Klammern und mit
// `oder_ergo`, das den Fehler abzieht); 1 für alles andere. `aufruf_dt` ist dann der Typ der Routine.
static g32
sem_aufruf_werte(SYN_knoten_t* knoten, SEM_datentyp_t** aufruf_dt)
{
    w32 ohne_fehler = false;
    while (knoten != NULL && knoten->ausdruck != NULL &&
           (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER || knoten->art == AST_KNOTEN_AUSDRUCK_ODER_ERGO))
    {
        if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
        {
            knoten = knoten->ausdruck->klammer.ausdruck;
        }
        else if (!ohne_fehler)
        {
            ohne_fehler = true;
            knoten = knoten->ausdruck->oder_ergo.ausdruck;
        }
        else
        {
            return 1;
        }
    }
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_AUFRUF || knoten->ausdruck == NULL ||
        knoten->ausdruck->aufruf.basis == NULL)
    {
        return 1;
    }
    SEM_datentyp_t* dt = knoten->ausdruck->aufruf.basis->datentyp;
    if (!Datentyp_Gültig(dt) || dt->art != SPF_DATENTYP_ART_ROUTINE)
    {
        return 1;
    }
    g32 werte = bis_feld_anzahl(dt->routine.rückgaben) - (ohne_fehler ? 1 : 0);
    if (werte < 2)
    {
        return 1;
    }
    *aufruf_dt = dt;
    return werte;
}

// `ergo F().`: jeder Wert des Aufrufs geht in die Rückgabe an seiner Stelle
static void
sem_ergo_weiterreichen(BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_t* routine_typ,
    BIS_feld_t einträge, const SEM_datentyp_t* aufruf_dt, g32 werte, SPF_spanne_t spanne)
{
    g32 erwartet = bis_feld_anzahl(routine_typ->routine.rückgaben);
    if (werte > erwartet)
    {
        char text[256];
        snprintf(text, sizeof(text),
            "»ergo« kann nicht %d Werte weiterreichen, die Routine gibt nur %d zurück; die Werte erst binden.",
            werte, erwartet);
        char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
        memcpy(kopie, text, strlen(text) + 1);
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text(kopie));
        return;
    }

    for (g32 i = 0; i < werte; ++i)
    {
        SEM_datentyp_t* ziel = *(SEM_datentyp_t**)bis_feld_zgr_element(routine_typ->routine.rückgaben, i);
        SEM_datentyp_t* quelle = *(SEM_datentyp_t**)bis_feld_zgr_element(aufruf_dt->routine.rückgaben, i);
        if (!Datentyp_Gültig(ziel) || !Datentyp_Gültig(quelle))
        {
            continue;
        }
        // Der Wert wird unverändert übernommen: aus `[N]T` entsteht dabei keine Sicht `[]T`
        w32 andere_form = ziel->art == SPF_DATENTYP_ART_FELD && quelle->art == SPF_DATENTYP_ART_FELD &&
            ziel->feld.anzahl != quelle->feld.anzahl;
        if (andere_form || !sem_datentypen_kompatibel(ziel, quelle, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(speicher, semantik->diagnostik, spanne, ziel, quelle);
        }
    }
    sem_ergo_auslassen_melden(speicher, semantik, routine_typ, einträge, 2, werte, spanne);
}

// Benannter Rückgabewert `ergo name = …` der laufenden Routine
static void
sem_verweis_rückgabe(SEM_t* semantik, const SEM_datentyp_t* routine_typ, g32 index, SPF_spanne_t anker)
{
    SYN_knoten_t* dekl = routine_typ->deklaration;
    if (semantik->verzeichnis == NULL || dekl == NULL || dekl->deklaration == NULL ||
        dekl->deklaration->routine.ausdruck == NULL)
    {
        return;
    }
    BIS_feld_t rückgaben = dekl->deklaration->routine.ausdruck->ausdruck->routine.rückgaben;
    if (index < bis_feld_anzahl(rückgaben))
    {
        SYN_rückgabe_eintrag_t* re = bis_feld_zgr_element(rückgaben, index);
        sem_verweis_auf(semantik, re->name, anker, re->spanne, SPF_NAME_VARIABLE, NULL);
    }
}

// Felder einer generischen Schablone bzw. eines Varianteneintrags. Zwischen ihnen kann `#wenn`
// stehen, das erst je Ausprägung entschieden wird: beide Zweige zählen.
static void
sem_verweise_felder(SEM_t* semantik, BIS_feld_t glieder, const BIS_feld_t* generik)
{
    for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(glieder, i);
        if (k == NULL)
        {
            continue;
        }
        if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            sem_verweise_felder(semantik, k->anweisung->bedingt.dann, generik);
            sem_verweise_felder(semantik, k->anweisung->bedingt.sonst, generik);
            continue;
        }
        if (k->kategorie != AST_KNOTEN_KATEGORIE_DEKLARATION || k->deklaration == NULL)
        {
            continue; // `#fehler`
        }
        for (g32 n = 0; n < bis_feld_anzahl(k->deklaration->namen); ++n)
        {
            SYN_knoten_t* name = bis_feld_zgr_element(k->deklaration->namen, n);
            if (name != NULL)
            {
                sem_verweis_auf(semantik, SynAusdr_Text(name).wert, name->spanne, name->spanne, SPF_NAME_FELD, NULL);
            }
        }
        sem_verweise_typ(semantik, k->deklaration->spezifizierung, generik, 0);
    }
}

static void
sem_verweise_einträge(SEM_t* semantik, BIS_feld_t einträge, const BIS_feld_t* generik)
{
    for (g32 i = 0; i < bis_feld_anzahl(einträge); ++i)
    {
        SYN_variante_eintrag_t* ve = bis_feld_zgr_element(einträge, i);
        if (ve->art == SYN_VARIANTE_EINTRAG_BEDINGT)
        {
            if (ve->bedingt != NULL && ve->bedingt->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
            {
                sem_verweise_einträge(semantik, ve->bedingt->anweisung->bedingt.dann, generik);
                sem_verweise_einträge(semantik, ve->bedingt->anweisung->bedingt.sonst, generik);
            }
            continue;
        }
        sem_verweis_auf(semantik, ve->name, ve->spanne, ve->spanne, SPF_NAME_VARIANTENFALL, NULL);
        sem_verweise_typ(semantik, ve->einzel_typ, generik, 0);
        for (g32 t = 0; t < bis_feld_anzahl(ve->tupel_typen); ++t)
        {
            sem_verweise_typ(semantik, bis_feld_zgr_element(ve->tupel_typen, t), generik, 0);
        }
        sem_verweise_felder(semantik, ve->felder, generik);
    }
}

static void
sem_verweise_generik_typ(SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (semantik == NULL || semantik->verzeichnis == NULL || knoten == NULL || knoten->deklaration == NULL)
    {
        return;
    }
    const BIS_feld_t* generik = &knoten->deklaration->generik_parameter;
    for (g32 i = 0; i < bis_feld_anzahl(*generik); ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(*generik, i);
        sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne,
            gp->ist_konst ? SPF_NAME_PARAMETER : SPF_NAME_TYPPARAMETER, NULL);
        sem_verweise_typ(semantik, gp->konst_typ, generik, 0);
        for (g32 s = 0; s < bis_feld_anzahl(gp->schranken); ++s)
        {
            sem_verweise_typ(semantik, bis_feld_zgr_element(gp->schranken, s), generik, 0);
        }
    }
    if (knoten->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
    {
        sem_verweise_typ(semantik, knoten->deklaration->typ_alias.ziel, generik, 0);
    }
    else if (knoten->art == AST_KNOTEN_DEKLARATION_VARIANTE)
    {
        SYN_knoten_t* va = knoten->deklaration->variante.ausdruck;
        if (va == NULL || va->ausdruck == NULL) return;
        sem_verweise_typ(semantik, va->ausdruck->variante.tag_typ, generik, 0);
        sem_verweise_einträge(semantik, va->ausdruck->variante.einträge, generik);
    }
    else if (knoten->art == AST_KNOTEN_DEKLARATION_SCHABLONE)
    {
        sem_verweise_felder(semantik, knoten->deklaration->schablone.eigenschaften, generik);
    }
    else if (knoten->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG)
    {
        sem_verweise_felder(semantik, knoten->deklaration->vereinigung.eigenschaften, generik);
    }
}

void
sem_verweise_impl_kopf(SEM_t* semantik, SYN_deklaration_t* deklaration)
{
    const BIS_feld_t* generik = &deklaration->generik_parameter;
    for (g32 i = 0; semantik->verzeichnis != NULL && i < bis_feld_anzahl(*generik); ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(*generik, i);
        sem_verweis_auf(semantik, gp->name, gp->spanne, gp->spanne, SPF_NAME_TYPPARAMETER, NULL);
        sem_verweise_typ(semantik, gp->konst_typ, generik, 0);
        for (g32 s = 0; s < bis_feld_anzahl(gp->schranken); ++s)
        {
            sem_verweise_typ(semantik, bis_feld_zgr_element(gp->schranken, s), generik, 0);
        }
    }
    sem_verweise_typ(semantik, deklaration->impl.vertrag_spez, generik, 0);
    sem_verweise_typ(semantik, deklaration->impl.ziel_spez, generik, 0);
    for (g32 i = 0; semantik->verzeichnis != NULL && i < bis_feld_anzahl(deklaration->wobei_schranken); ++i)
    {
        SYN_wobei_schranke_t* ws = bis_feld_zgr_element(deklaration->wobei_schranken, i);
        sem_verweise_typ(semantik, ws->ziel_spez, generik, 0);
        for (g32 s = 0; s < bis_feld_anzahl(ws->schranken); ++s)
        {
            sem_verweise_typ(semantik, bis_feld_zgr_element(ws->schranken, s), generik, 0);
        }
    }
}

void
sem_verweis_gruppe(SEM_t* semantik, BIS_text_t name, SPF_spanne_t anker, SPF_spanne_t gruppe_anker)
{
    if (semantik == NULL || semantik->verzeichnis == NULL)
    {
        return;
    }
    spf_verzeichnis_gruppe(semantik->verzeichnis, name, anker, gruppe_anker);
}

void
sem_verweise_typ(SEM_t* semantik, SYN_knoten_t* spez, const BIS_feld_t* generik, g32 tiefe)
{
    if (semantik == NULL || semantik->verzeichnis == NULL || spez == NULL || tiefe > SEM_MAX_TIEFE ||
        spez->kategorie != AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG || spez->spezifizierung == NULL)
    {
        return;
    }

    SYN_spezifizierung_t* s = spez->spezifizierung;
    switch (spez->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
        {
            BIS_text_t name = s->bezeichner.name;
            SYN_generik_param_t* parameter = NULL;
            for (g32 i = 0; generik != NULL && i < bis_feld_anzahl(*generik) && parameter == NULL; ++i)
            {
                SYN_generik_param_t* gp = bis_feld_zgr_element(*generik, i);
                if (bis_text_ist_gleich(gp->name, name))
                {
                    parameter = gp;
                }
            }
            if (parameter != NULL)
            {
                sem_verweis_auf(semantik, name, spez->spanne, parameter->spanne, SPF_NAME_TYPPARAMETER, NULL);
            }
            else if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_EGO_TYP)))
            {
                sem_verweis_auf(semantik, name, spez->spanne, spez->spanne, SPF_NAME_TYP, NULL);
            }
            else
            {
                sem_verweis(semantik, spez->spanne, spf_sem_zone_symbol_suchen(semantik->zone, name, true));
            }
            for (g32 i = 0; i < bis_feld_anzahl(s->bezeichner.typ_argumente); ++i)
            {
                sem_verweise_typ(semantik, bis_feld_zgr_element(s->bezeichner.typ_argumente, i), generik, tiefe + 1);
            }
        } break;

        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
            sem_verweise_typ(semantik, s->feld.basis, generik, tiefe + 1);
            sem_verweise_typ(semantik, s->feld.index, generik, tiefe + 1);
            break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
            sem_verweise_typ(semantik, s->zeiger.basis, generik, tiefe + 1);
            break;

        case AST_KNOTEN_SPEZIFIZIERUNG_DYN:
            sem_verweise_typ(semantik, s->dyn.vertrag_spez, generik, tiefe + 1);
            break;

        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
        {
            SEM_symbol_t* modul = !Spezifizierung_Gültig(s->assoziiert.vertrag_spez)
                ? sem_spezifizierung_modul_suchen(semantik, semantik->zone, s->assoziiert.basis_spez, true)
                : NULL;
            if (modul != NULL && modul->zone != NULL)
            {
                sem_verweis(semantik, spez->spanne, sem_modul_symbol(modul->zone, s->assoziiert.name));
            }
            else
            {
                sem_verweise_typ(semantik, s->assoziiert.basis_spez, generik, tiefe + 1);
                sem_verweise_typ(semantik, s->assoziiert.vertrag_spez, generik, tiefe + 1);
                if (s->assoziiert.name.größe > 0)
                {
                    sem_verweis_auf(semantik, s->assoziiert.name, spez->spanne, spez->spanne, SPF_NAME_TYP, NULL);
                }
            }
            for (g32 i = 0; i < bis_feld_anzahl(s->assoziiert.typ_argumente); ++i)
            {
                sem_verweise_typ(semantik, bis_feld_zgr_element(s->assoziiert.typ_argumente, i), generik, tiefe + 1);
            }
        } break;

        default:
            break;
    }
}

void
sem_verweis_auf(
    SEM_t* semantik,
    BIS_text_t name,
    SPF_spanne_t anker,
    SPF_spanne_t dekl_anker,
    g32 art,
    SEM_datentyp_t* datentyp)
{
    if (art == SPF_NAME_FELD)
    {
        sem_panik_benutzung_merken(semantik, name, anker);
    }
    if (semantik == NULL || semantik->verzeichnis == NULL)
    {
        return;
    }
    spf_verzeichnis_melden(semantik->verzeichnis, name, anker, dekl_anker, art, datentyp);
}

void
sem_korrektur_name(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, BIS_text_t name, w32 nur_typen)
{
    SPF_korrektur_t* k = spf_diagnostik_korrektur(speicher, semantik->diagnostik, SPF_KORREKTUR_NAME);
    if (k != NULL)
    {
        k->name = name;
        k->zone = zone;
        k->nur_typen = nur_typen;
        k->nur_zone = zone != semantik->zone;
    }
}

void
sem_zone_betreten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone)
{
    if (zone == NULL)
    {
        zone = spf_sem_zone(speicher, bis_text(""), semantik->zone);
    }

    semantik->zone = zone;
}

void
sem_zone_verlassen(SEM_t* semantik)
{
    if (semantik != NULL && semantik->zone != NULL && semantik->zone->über != NULL)
    {
        semantik->zone = semantik->zone->über;
    }
}

void
sem_system_zone_init(BIS_speicher_t* speicher, SEM_zone_t* zone)
{
    if (speicher == NULL || zone == NULL)
    {
        return;
    }

    SEM_datentyp_t* dt_bool = NULL;
    SEM_datentyp_t* dt_einheit = NULL;

#define I(N, A, M, G)                                                                                       \
    {                                                                                                       \
        SEM_datentyp_t* _dt = sem_datentyp(speicher, (A), (G), true, (M));                                  \
        SEM_symbol_t _sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_DATENTYP, SYM_BEHANDELT, bis_text(#N), _dt); \
        SEM_symbol_t* _reg = spf_sem_zone_symbol_registrieren(speicher, zone, bis_text(#N), &_sym);         \
        if (_dt != NULL) { _dt->symbol = _reg; }                                                            \
        if ((A) == SPF_DATENTYP_ART_BOOL) { dt_bool = _dt; }                                                \
        if ((A) == SPF_DATENTYP_ART_EINHEIT) { dt_einheit = _dt; }                                          \
    }          

    g32 m_nat = SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH | SPF_DATENTYP_MERKMAL_VORZEICHENLOS;
    g32 m_ganz = SPF_DATENTYP_MERKMAL_ARITHMETISCH | SPF_DATENTYP_MERKMAL_INTRINSISCH;

    SPF_SYSTEM_DATENTYPEN(I)
#undef I

    if (dt_bool == NULL)
    {
        dt_bool = sem_system_typ_suchen(zone, "Bool");
    }
    if (dt_einheit == NULL)
    {
        dt_einheit = sem_system_typ_suchen(zone, "Einheit");
    }

    {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_WAHR);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, dt_bool);
        spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_UNWAHR);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, dt_bool);
        spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }

    {
        BIS_text_t text = bis_text(SCHLÜSSELWORT_NICHTS);
        SEM_symbol_t sym = sem_symbol_datentyp(speicher, spf_spanne(), SYM_KONSTANTE, SYM_BEHANDELT, text, dt_einheit);
        spf_sem_zone_symbol_registrieren(speicher, zone, text, &sym);
    }
}

BIS_text_t
sem_markierung_neu(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t markierung)
{
    char erg[1024];
    g32 länge = snprintf(
        erg,
        sizeof(erg),
        "%.*s_%d",
        (int)markierung.größe,
        markierung.daten != NULL ? markierung.daten : "",
        semantik->markierung_index++);
    if (länge < 0)
    {
        länge = 0;
    }
    else if (länge >= (g32)sizeof(erg))
    {
        länge = (g32)sizeof(erg) - 1;
    }

    char* daten = speicher->Anfordern(speicher, (g64)länge + 1);
    bis_speicher_kopieren(daten, erg, länge + 1);

    return (BIS_text_t){ .daten = daten, .größe = länge, .länge = bis_text_länge(bis_text(daten)) };
}
