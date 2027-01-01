#include "spf/inspektor.h"

#include "bis/json.h"
#include "spf/bau.h"
#include "spf/lexer.h"
#include "spf/lsp.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/vm_fremd.h"
#include "spf/werkbank.h"

#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

#include "spf/inspektor_werte.c"

#define INS_POST_TAKT 4096 // so viele Befehle laufen zwischen zwei Blicken in die Post
#define INS_WÄCHTER_TAKT_MS    10  // so oft sieht er nach, solange eine Pause oder das Ende aussteht
#define INS_WÄCHTER_GEDULD_NS  100000000ULL  // läuft das Programm, hält es vorher von selbst
#define INS_TRENNEN_GEDULD_NS  2000000000ULL // so lange darf es nach `disconnect` noch dauern
#define INS_FASERN_HÖCHSTENS 200 // so viele nennt er dem Editor; der fragt zu jeder nach dem Aufrufstapel

// Was der Inspektor zu jedem Befehl der VM weiß
#define INS_MARKE_ANWEISUNG  1 // hier darf er nach einem Schritt stehen bleiben
#define INS_MARKE_HALTEPUNKT 2
#define INS_MARKE_FREMD      4 // wartet womöglich, in C etwa auf Eingabe

typedef enum INS_schritt_e
{
    INS_SCHRITT_KEINER = 0,
    INS_SCHRITT_EINTRITT, // bis zur ersten Anweisung der Startroutine
    INS_SCHRITT_PAUSE,    // die nächste Anweisung, egal in welchem Faden
    INS_SCHRITT_HINEIN,
    INS_SCHRITT_ÜBER,
    INS_SCHRITT_HINAUS,
} INS_schritt_e;

typedef enum INS_phase_e
{
    INS_PHASE_LEER = 0,  // noch nichts übersetzt
    INS_PHASE_BEREIT,    // übersetzt; wartet auf `configurationDone`
    INS_PHASE_LÄUFT,
    INS_PHASE_STEHT,
    INS_PHASE_FERTIG,    // das Programm ist zu Ende
} INS_phase_e;

typedef struct INS_haltepunkt_t
{
    g32 kennung;
    BIS_text_t pfad;
    g32 zeile;           // 0: es gibt dort und dahinter keine Anweisung
    BIS_text_t bedingung;
    BIS_text_t protokoll; // nicht leer: nur diese Meldung ausgeben, nicht anhalten
    g64 treffer_nötig;   // hält erst beim so vielten Mal
    g64 treffer;
} INS_haltepunkt_t;

// Ein Aufruf auf dem Stapel, solange das Programm steht
typedef struct INS_rahmen_t
{
    const SPF_vm_ebene_t* ebene;
    const SPF_vm_rahmen_t* rahmen;
    g32 pc; // der Befehl, der ansteht oder gerade läuft
} INS_rahmen_t;

typedef struct SPF_inspektor_t SPF_inspektor_t;

// Was die Fäden der VM vom Inspektor kennen. Ein aufgegebener Faden meldet sich eventuell erst, wenn der
// Inspektor schon fort ist; deshalb liegt das hier für sich, im Speicher des Betriebssystems
typedef struct INS_anschluss_t
{
    SPF_vm_inspektion_t zuschauer;
    // Mehrere Fäden: wer anhält, behält die Sperre, bis es weitergeht. Dadurch stehen alle anderen auch
    BIS_sperre_t sperre;
    SPF_inspektor_t* inspektor; // unter `sperre`; NULL: der Lauf ist vorbei
} INS_anschluss_t;

struct SPF_inspektor_t
{
    BIS_betriebssystem_t bs;
    const SPF_inspektor_leitung_t* leitung;
    const SPF_inspektor_vorgabe_t* vorgabe;
    BIS_speicher_t dauer;     // lebt so lange wie der Inspektor
    BIS_speicher_t punkte;    // Haltepunkte: Sie kommen auch, während das Programm läuft und `dauer` benutzt
    BIS_speicher_t kurz;      // für eine Nachricht
    BIS_speicher_t stand;     // solange das Programm steht: Verweise und Rahmen
    BIS_speicher_marke_t stand_leer;
    BIS_json_schreiber_t antwort;
    g64 folge;

    SPF_schöpfer_t schöpfer;
    SPF_bau_einstellungen_t einstellungen;
    SPF_bau_ergebnis_t bau;
    SPF_vm_programm_t* prog;
    INS_anschluss_t* anschluss;
    INS_phase_e phase;
    w32 startbereit;     // `configurationDone` ist da
    w32 getrennt;        // `disconnect`: nichts mehr tun
    g32 abbruch;         // das Programm soll enden

    n8* marken;          // INS_MARKE_* je Befehl
    g32* zeilen;         // Zeile je Befehl, 0: ohne Quellstelle
    n64 befehle;
    n64 befehle_platz;
    n64 routinen;        // so viele sind in `marken`
    g32 start_routine;
    w32 ohne_halt; // `noDebug`: nur laufen lassen
    BIS_text_t* pfade;   // vollständiger Pfad je Quelle
    n64 quellen;
    n64 quellen_platz;
    BIS_SegmentFeld(INS_haltepunkt_t) haltepunkte;
    g32 nächste_kennung;

    // Unter `anschluss->sperre`: die unterste Ebene jedes Fadens und jeder Faser, die älteste zuerst
    SPF_vm_ebene_t* erster_faden;
    SPF_vm_ebene_t* letzter_faden;
    g32 takt;

    INS_schritt_e schritt;
    n64 schritt_faden;
    g32 schritt_tiefe;
    g32 schritt_zeile;
    g32 schritt_quelle;

    // Aufrufe in Ausdrücken (inspektor_aufruf.c)
    BIS_tabelle_t* aufrufe;      // INS_aufruf_t je Routine, Variablen und Text
    BIS_text_t aufrufe_gesperrt; // nicht leer: warum in diesem Lauf keine neuen mehr gehen
    w32 ohne_aufrufe;            // der laufende Ausdruck darf nichts ausführen

    // Nur solange das Programm steht
    const SPF_vm_ebene_t* ebene;
    w32 fehler_steht;    // wegen eines Laufzeitfehlers
    w32 im_warten;       // der Wächter hat angehalten: `ebene` ist mitten in einem Befehl
    w32 fehler_gemeldet;
    w32 fasern_gemeldet; // dass die Liste nicht alle nennt
    BIS_SegmentFeld(INS_rahmen_t) rahmen;
    BIS_SegmentFeld(INS_verweis_t) verweise;

    BIS_faden_t wächter;
    g32 wächter_ende; // atomar: das Programm ist fertig
};

// --- Nachrichten schreiben ---

static BIS_text_t
ins_text_kopieren(BIS_speicher_t* speicher, BIS_text_t text)
{
    char* daten = (char*)speicher->Anfordern(speicher, text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(daten, text.daten, (size_t)text.größe);
    }
    daten[text.größe] = '\0';
    return (BIS_text_t){ .daten = daten, .größe = text.größe, .länge = 0 };
}

static void
ins_senden(SPF_inspektor_t* i)
{
    i->leitung->Schreiben(i->leitung->kontext, bis_json_schreiber_text(&i->antwort));
    bis_json_schreiber_leeren(&i->antwort);
}

static void
ins_lauf_melden(SPF_inspektor_t* i, SPF_inspektor_lauf_e lauf)
{
    if (i->leitung->Lauf != NULL)
    {
        i->leitung->Lauf(i->leitung->kontext, lauf);
    }
}

// Beginnt ein Ereignis; der Aufrufer schreibt die Felder von `body` und ruft `ins_ereignis_ende`
static BIS_json_schreiber_t*
ins_ereignis_anfang(SPF_inspektor_t* i, const char* name)
{
    bis_json_schreiber_leeren(&i->antwort);
    ins_format(&i->antwort, "{\"seq\":%lld,\"type\":\"event\",\"event\":\"%s\",\"body\":{", (long long)++i->folge, name);
    return &i->antwort;
}

static void
ins_ereignis_ende(SPF_inspektor_t* i)
{
    bis_json_schreiber_cstr(&i->antwort, "}}");
    ins_senden(i);
}

static void
ins_ausgabe_senden(SPF_inspektor_t* i, const char* art, BIS_text_t text)
{
    BIS_json_schreiber_t* z = ins_ereignis_anfang(i, "output");
    ins_format(z, "\"category\":\"%s\",\"output\":", art);
    bis_json_schreiber_str(z, text);
    ins_ereignis_ende(i);
}

static BIS_json_schreiber_t*
ins_antwort_anfang(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage)
{
    bis_json_schreiber_leeren(&i->antwort);
    ins_format(&i->antwort, "{\"seq\":%lld,\"type\":\"response\",\"request_seq\":%lld,\"success\":true,\"command\":",
        (long long)++i->folge, (long long)bis_json_ganz_wert(bis_json_objekt_feld(anfrage, "seq"), 0));
    bis_json_schreiber_str(&i->antwort, bis_json_text_wert(bis_json_objekt_feld(anfrage, "command")));
    bis_json_schreiber_cstr(&i->antwort, ",\"body\":{");
    return &i->antwort;
}

static void
ins_antwort_ende(SPF_inspektor_t* i)
{
    bis_json_schreiber_cstr(&i->antwort, "}}");
    ins_senden(i);
}

static void
ins_antwort_leer(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage)
{
    ins_antwort_anfang(i, anfrage);
    ins_antwort_ende(i);
}

static void
ins_ablehnen(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, BIS_text_t grund)
{
    BIS_json_schreiber_t* z = &i->antwort;
    bis_json_schreiber_leeren(z);
    ins_format(z, "{\"seq\":%lld,\"type\":\"response\",\"request_seq\":%lld,\"success\":false,\"command\":",
        (long long)++i->folge, (long long)bis_json_ganz_wert(bis_json_objekt_feld(anfrage, "seq"), 0));
    bis_json_schreiber_str(z, bis_json_text_wert(bis_json_objekt_feld(anfrage, "command")));
    bis_json_schreiber_cstr(z, ",\"message\":");
    bis_json_schreiber_str(z, grund);
    bis_json_schreiber_cstr(z, ",\"body\":{\"error\":{\"id\":1,\"format\":");
    // `{name}` wäre darin ein Platzhalter
    BIS_text_t format = ins_text_kopieren(&i->kurz, grund);
    for (g64 k = 0; k < format.größe; ++k)
    {
        format.daten[k] = format.daten[k] == '{' ? '(' : format.daten[k] == '}' ? ')' : format.daten[k];
    }
    bis_json_schreiber_str(z, format);
    bis_json_schreiber_cstr(z, "}}}");
    ins_senden(i);
}

// --- Aufrufstapel ---

static const SPF_ir_ort_t*
ins_ort(const SPF_inspektor_t* i, g32 pc)
{
    static const SPF_ir_ort_t keiner = {0};
    return pc >= 0 && (n64)pc < i->befehle ? bis_sf_element(&i->prog->orte, (n64)pc) : &keiner;
}

static g32
ins_tiefe(const SPF_vm_ebene_t* ebene)
{
    return ebene->rahmen_darunter + ebene->tiefe;
}

static INS_rahmen_t
ins_rahmen_bilden(const SPF_inspektor_t* i, const SPF_vm_ebene_t* ebene, g32 tiefe)
{
    const SPF_vm_rahmen_t* r = &ebene->rahmen_stapel[tiefe];
    // Nur der oberste Aufruf der angehaltenen Ebene steht vor seinem Befehl, alle anderen sind mitten in einem
    w32 steht_davor = ebene == i->ebene && tiefe == ebene->tiefe && !i->fehler_steht && !i->im_warten;
    g32 anfang = ((SPF_vm_routine_t*)bis_sf_element(&i->prog->routinen, (n64)r->routine_id))->code_start;
    g32 pc = steht_davor || r->pc <= anfang ? r->pc : r->pc - 1;
    return (INS_rahmen_t){ .ebene = ebene, .rahmen = r, .pc = pc };
}

// Nummer eines Aufrufs, wie sie `frameId` nennt
static g32
ins_rahmen_merken(SPF_inspektor_t* i, INS_rahmen_t rahmen)
{
    bis_sf_hinzufügen(&i->stand, &i->rahmen, rahmen);
    return (g32)bis_sf_anzahl(&i->rahmen);
}

static const INS_rahmen_t*
ins_rahmen_suchen(SPF_inspektor_t* i, g64 kennung)
{
    return kennung >= 1 && (n64)kennung <= bis_sf_anzahl(&i->rahmen) ? bis_sf_element(&i->rahmen, (n64)kennung - 1) : NULL;
}

// --- Variablen ---

static w32
ins_name_sichtbar(BIS_text_t name)
{
    return name.größe > 0 && name.daten[0] != '$' &&
        !(name.größe >= 2 && name.daten[0] == '_' && name.daten[1] == '_');
}

static w32
ins_variable_gilt(const SPF_inspektor_t* i, const INS_rahmen_t* r, const SPF_ir_variable_t* v)
{
    const SPF_ir_ort_t* ort = ins_ort(i, r->pc);
    return ins_name_sichtbar(v->name) && v->quelle == ort->quelle && v->von >= 0 && v->von <= ort->versatz &&
        ort->versatz < v->bis;
}

static SPF_ir_routine_t*
ins_ir_routine(const SPF_inspektor_t* i, const INS_rahmen_t* r)
{
    return bis_sf_element(&i->prog->modul->routinen, (n64)r->rahmen->routine_id);
}

static n64
ins_variable_adresse(const INS_rahmen_t* r, const SPF_ir_variable_t* v)
{
    return v->adresse == SPF_IR_WERT_UNGÜLTIG ? 0 : r->ebene->reg_stapel[r->rahmen->reg_basis + v->adresse].n;
}

// Die Variable, die `name` hier bezeichnet: von mehreren die innerste
static const SPF_ir_variable_t*
ins_variable_suchen(const SPF_inspektor_t* i, const INS_rahmen_t* r, BIS_text_t name)
{
    SPF_ir_routine_t* routine = ins_ir_routine(i, r);
    const SPF_ir_variable_t* erg = NULL;
    for (n64 k = 0; k < bis_sf_anzahl(&routine->variablen); ++k)
    {
        const SPF_ir_variable_t* v = bis_sf_element(&routine->variablen, k);
        if (bis_text_ist_gleich(v->name, name) && ins_variable_gilt(i, r, v) && (erg == NULL || v->von >= erg->von))
        {
            erg = v;
        }
    }
    return erg;
}

static n64
ins_globale_adresse(const INS_rahmen_t* r, n64 index)
{
    return vm_adresse(r->ebene->mem, bis_sf_wert(&r->ebene->prog->global_versätze, index));
}

static g32
ins_verweis_anlegen(SPF_inspektor_t* i, INS_verweis_t verweis)
{
    bis_sf_hinzufügen(&i->stand, &i->verweise, verweis);
    return (g32)bis_sf_anzahl(&i->verweise);
}

static void
ins_text_feld_schreiben(BIS_json_schreiber_t* z, const char* schlüssel, const BIS_json_schreiber_t* wert)
{
    bis_json_schreiber_schlüssel(z, schlüssel);
    bis_json_schreiber_str(z, bis_json_schreiber_text(wert));
}

// Wert, Typ und Verweis, wie sie in `variables` und `evaluate` stehen
static void
ins_wert_felder_schreiben(
    SPF_inspektor_t* i, const char* wert_name, g32 rahmen, SEM_datentyp_t* dt, n64 adresse, BIS_text_t ausdruck)
{
    BIS_json_schreiber_t* z = &i->antwort;
    BIS_json_schreiber_t puffer;
    bis_json_schreiber_init(&puffer, i->bs);
    const INS_rahmen_t* r = ins_rahmen_suchen(i, rahmen);

    dt = sem_datentyp_voll(dt);
    ins_kurz_schreiben(r->ebene, &puffer, dt, adresse, 0);
    ins_text_feld_schreiben(z, wert_name, &puffer);
    bis_json_schreiber_leeren(&puffer);
    ins_datentyp_schreiben(&puffer, dt);
    bis_json_schreiber_zeichen(z, ',');
    ins_text_feld_schreiben(z, "type", &puffer);
    bis_json_schreiber_zerstören(&puffer);

    g32 verweis = 0;
    if (ins_hat_kinder(dt, adresse))
    {
        verweis = ins_verweis_anlegen(i, (INS_verweis_t){
            .art = INS_VERWEIS_WERT, .rahmen = rahmen, .datentyp = dt, .adresse = adresse, .ausdruck = ausdruck });
        g64 elemente = ins_elemente_anzahl(dt, adresse);
        if (elemente > 0)
        {
            ins_format(z, ",\"indexedVariables\":%lld", (long long)elemente);
        }
    }
    ins_format(z, ",\"variablesReference\":%d", verweis);
}

typedef struct INS_kinder_t
{
    SPF_inspektor_t* i;
    g32 rahmen;
    BIS_text_t ausdruck; // des Elternwerts
    g64 geschrieben;
} INS_kinder_t;

// Wie man `name` in einem Ausdruck unter dem Elternwert schreibt: `davor`, Elternwert, `mitte`, Name, `danach`.
// Leer, wenn schon der Elternwert keinen Ausdruck hat
static BIS_text_t
ins_ausdruck_bilden(INS_kinder_t* k, const char* davor, const char* mitte, BIS_text_t name, const char* danach)
{
    if (k->ausdruck.größe <= 0)
    {
        return (BIS_text_t){0};
    }
    g64 größe = k->ausdruck.größe + name.größe + (g64)(strlen(davor) + strlen(mitte) + strlen(danach));
    char* daten = (char*)k->i->stand.Anfordern(&k->i->stand, größe + 1);
    snprintf(daten, (size_t)größe + 1, "%s%.*s%s%.*s%s", davor, (int)k->ausdruck.größe, k->ausdruck.daten, mitte,
        (int)name.größe, name.daten != NULL ? name.daten : "", danach);
    return (BIS_text_t){ .daten = daten, .größe = größe, .länge = 0 };
}

static void
ins_kind_schreiben(INS_kinder_t* k, BIS_text_t name, BIS_text_t ausdruck, SEM_datentyp_t* dt, n64 adresse)
{
    BIS_json_schreiber_t* z = &k->i->antwort;
    bis_json_schreiber_cstr(z, k->geschrieben > 0 ? ",{" : "{");
    k->geschrieben += 1;
    bis_json_schreiber_schlüssel(z, "name");
    bis_json_schreiber_str(z, name);
    if (ausdruck.größe > 0)
    {
        bis_json_schreiber_zeichen(z, ',');
        bis_json_schreiber_schlüssel(z, "evaluateName");
        bis_json_schreiber_str(z, ausdruck);
    }
    bis_json_schreiber_zeichen(z, ',');
    ins_wert_felder_schreiben(k->i, "value", k->rahmen, dt, adresse, ausdruck);
    bis_json_schreiber_zeichen(z, '}');
}

static void
ins_felder_auflisten(INS_kinder_t* k, SEM_datentyp_t* dt, n64 adresse, w32 in_ausdruck)
{
    for (g32 n = 0; n < bis_feld_anzahl(dt->schablone.eigenschaften); ++n)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, n);
        ins_kind_schreiben(k, e->name, in_ausdruck ? ins_ausdruck_bilden(k, "", "/", e->name, "") : (BIS_text_t){0}, e->datentyp,
            adresse + (n64)e->versatz);
    }
}

static BIS_text_t
ins_index_name(char* puffer, size_t größe, g64 index)
{
    int n = snprintf(puffer, größe, "[%lld]", (long long)index);
    return (BIS_text_t){ .daten = puffer, .größe = n, .länge = 0 };
}

static void
ins_elemente_auflisten(INS_kinder_t* k, SEM_datentyp_t* dt, n64 adresse, g64 start, g64 anzahl)
{
    char puffer[32];
    g64 länge = ins_elemente_anzahl(dt, adresse);
    g64 ende = anzahl > 0 && anzahl < INS_SEITE ? start + anzahl : start + INS_SEITE;
    ende = ende < länge ? ende : länge;
    w32 ist_bündel = sem_datentyp_ist_bündel(dt);
    if (dt->art == SPF_DATENTYP_ART_FELD || ist_bündel)
    {
        SEM_datentyp_t* element = sem_datentyp_voll(ist_bündel ? dt->bündel.basis : dt->feld.basis);
        n64 daten = adresse;
        if (!ist_bündel && dt->feld.anzahl < 0 && !ins_lesen(adresse, &daten, 8))
        {
            return;
        }
        for (g64 n = start; n < ende; ++n)
        {
            BIS_text_t name = ins_index_name(puffer, sizeof(puffer), n);
            ins_kind_schreiben(k, name, ins_ausdruck_bilden(k, "", "", name, ""), element,
                daten + (n64)(n * element->größe));
        }
        return;
    }

    INS_sammlung_t s = ins_sammlung(dt, adresse);
    g64 platz = -1;
    for (g64 n = 0; n < ende; ++n)
    {
        if (s.art == INS_SAMMLUNG_LISTE || s.art == INS_SAMMLUNG_RING)
        {
            g64 stelle = s.art == INS_SAMMLUNG_RING ? (s.anfang + n) % s.kapazität : n;
            if (n >= start)
            {
                BIS_text_t name = ins_index_name(puffer, sizeof(puffer), n);
                ins_kind_schreiben(k, name, ins_ausdruck_bilden(k, "", "", name, ""), s.element,
                    s.daten + (n64)(stelle * s.element->größe));
            }
            continue;
        }
        platz = ins_tabelle_nächster(&s, platz + 1);
        SEM_datentyp_schablone_eigenschaft_t* schlüssel = ins_feld_suchen(s.element, "schlüssel");
        SEM_datentyp_schablone_eigenschaft_t* wert = ins_feld_suchen(s.element, "wert");
        if (platz < 0 || schlüssel == NULL || wert == NULL)
        {
            return;
        }
        if (n < start)
        {
            continue;
        }
        n64 basis = s.daten + (n64)(platz * s.element->größe);
        if (s.art == INS_SAMMLUNG_MENGE)
        {
            ins_kind_schreiben(k, ins_index_name(puffer, sizeof(puffer), n), (BIS_text_t){0}, schlüssel->datentyp,
                basis + (n64)schlüssel->versatz);
            continue;
        }
        BIS_json_schreiber_t name;
        bis_json_schreiber_init(&name, k->i->bs);
        bis_json_schreiber_zeichen(&name, '[');
        ins_kurz_schreiben(ins_rahmen_suchen(k->i, k->rahmen)->ebene, &name, schlüssel->datentyp,
            basis + (n64)schlüssel->versatz, 1);
        bis_json_schreiber_zeichen(&name, ']');
        BIS_text_t text = bis_json_schreiber_text(&name);
        ins_kind_schreiben(k, text, ins_ausdruck_bilden(k, "", "", text, ""), wert->datentyp, basis + (n64)wert->versatz);
        bis_json_schreiber_zerstören(&name);
    }
}

// Die Felder eines Wertes; ein Zeiger zeigt gleich die seines Ziels
static void
ins_wert_auflisten(INS_kinder_t* k, SEM_datentyp_t* dt, n64 adresse, w32 roh, g64 start, g64 anzahl)
{
    if (ins_ist_dyn(dt))
    {
        n64 paar[2] = {0};
        SEM_datentyp_t* typ = ins_lesen(adresse, paar, 16) ? ins_dyn_typ(k->i->ebene, paar[1]) : NULL;
        if (typ != NULL)
        {
            ins_kind_schreiben(k, bis_text("*"), ins_ausdruck_bilden(k, "(*", ")", bis_text(""), ""), typ, paar[0]);
        }
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        n64 ziel = 0;
        SEM_datentyp_t* basis = sem_datentyp_voll(dt->zeiger.basis);
        if (!ins_lesen(adresse, &ziel, 8))
        {
            return;
        }
        if (dt->zeiger.ist_mehrfach)
        {
            // Wie viele es sind, weiß nur das Programm
            ins_kind_schreiben(k, bis_text("[0]"), ins_ausdruck_bilden(k, "", "[0]", bis_text(""), ""), basis, ziel);
            return;
        }
        if (basis->art != SPF_DATENTYP_ART_SCHABLONE && basis->art != SPF_DATENTYP_ART_VEREINIGUNG)
        {
            ins_kind_schreiben(k, bis_text("*"), ins_ausdruck_bilden(k, "(*", ")", bis_text(""), ""), basis, ziel);
            return;
        }
        dt = basis;
        adresse = ziel;
    }
    if (!roh && ins_elemente_anzahl(dt, adresse) >= 0)
    {
        ins_elemente_auflisten(k, dt, adresse, start, anzahl);
        if (dt->art == SPF_DATENTYP_ART_SCHABLONE && start == 0)
        {
            BIS_json_schreiber_t* z = &k->i->antwort;
            g32 verweis = ins_verweis_anlegen(k->i, (INS_verweis_t){
                .art = INS_VERWEIS_ROH, .rahmen = k->rahmen, .datentyp = dt, .adresse = adresse, .ausdruck = k->ausdruck });
            ins_format(z, "%s{\"name\":\"Aufbau\",\"value\":\"\",\"variablesReference\":%d,"
                "\"presentationHint\":{\"kind\":\"virtual\"}}", k->geschrieben > 0 ? "," : "", verweis);
            k->geschrieben += 1;
        }
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        ins_felder_auflisten(k, dt, adresse, k->ausdruck.größe > 0);
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        g64 kennzahl = 0;
        SEM_datentyp_variante_eintrag_t* e = ins_variante_eintrag(dt, adresse, &kennzahl);
        n64 daten = adresse + (n64)dt->variante.payload_versatz;
        if (e != NULL && e->art == SYN_VARIANTE_EINTRAG_EINZEL)
        {
            ins_kind_schreiben(k, e->name, (BIS_text_t){0}, e->einzel_typ, daten);
        }
        else if (e != NULL && e->art == SYN_VARIANTE_EINTRAG_TUPEL)
        {
            char puffer[32];
            for (g32 n = 0; n < bis_feld_anzahl(e->tupel_typen); ++n)
            {
                ins_kind_schreiben(k, ins_index_name(puffer, sizeof(puffer), n), (BIS_text_t){0},
                    *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, n),
                    daten + (n64)*(g64*)bis_feld_zgr_element(e->tupel_versätze, n));
            }
        }
        else if (e != NULL && e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL)
        {
            ins_felder_auflisten(k, e->felder_schablone, daten, false);
        }
    }
}

static void
ins_variablen_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    g64 nummer = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "variablesReference"), 0);
    if (nummer < 1 || (n64)nummer > bis_sf_anzahl(&i->verweise))
    {
        ins_ablehnen(i, anfrage, bis_text("Diese Variable gibt es nicht mehr"));
        return;
    }
    INS_verweis_t verweis = bis_sf_wert(&i->verweise, (n64)nummer - 1);
    const INS_rahmen_t* r = ins_rahmen_suchen(i, verweis.rahmen);
    g64 start = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "start"), 0);
    g64 anzahl = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "count"), 0);
    start = start > 0 ? start : 0;
    BIS_text_t filter = bis_json_text_wert(bis_json_objekt_feld(argumente, "filter"));

    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    bis_json_schreiber_cstr(z, "\"variables\":[");
    INS_kinder_t k = { .i = i, .rahmen = verweis.rahmen, .ausdruck = verweis.ausdruck };
    if (verweis.art == INS_VERWEIS_LOKALE)
    {
        SPF_ir_routine_t* routine = ins_ir_routine(i, r);
        for (n64 n = 0; n < bis_sf_anzahl(&routine->variablen); ++n)
        {
            const SPF_ir_variable_t* v = bis_sf_element(&routine->variablen, n);
            if (ins_variable_gilt(i, r, v) && ins_variable_suchen(i, r, v->name) == v)
            {
                ins_kind_schreiben(&k, v->name, v->name, v->datentyp, ins_variable_adresse(r, v));
            }
        }
    }
    else if (verweis.art == INS_VERWEIS_GLOBALE)
    {
        for (n64 n = 0; n < bis_sf_anzahl(&i->prog->modul->globale); ++n)
        {
            SPF_ir_global_t* g = bis_sf_element(&i->prog->modul->globale, n);
            BIS_text_t name = spf_ir_kurzname(g->name);
            if (g->datentyp != NULL && ins_name_sichtbar(name))
            {
                ins_kind_schreiben(&k, name, name, g->datentyp, ins_globale_adresse(r, n));
            }
        }
    }
    else if (!bis_text_ist_gleich(filter, bis_text("named")) || ins_elemente_anzahl(verweis.datentyp, verweis.adresse) < 0)
    {
        ins_wert_auflisten(&k, verweis.datentyp, verweis.adresse, verweis.art == INS_VERWEIS_ROH, start, anzahl);
    }
    bis_json_schreiber_zeichen(z, ']');
    ins_antwort_ende(i);
}

#include "spf/inspektor_ausdruck.c"

// --- Anhalten und Weiterlaufen ---

static void ins_post(SPF_inspektor_t* i, w32 warten);

static void
ins_stand_verwerfen(SPF_inspektor_t* i)
{
    bis_speicher_bis_marke_zurücksetzen(&i->stand, i->stand_leer);
    bis_sf_init(&i->rahmen);
    bis_sf_init(&i->verweise);
}

static void
ins_anhalten(SPF_inspektor_t* i, const SPF_vm_ebene_t* ebene, const char* grund, BIS_text_t text, g32 haltepunkt)
{
    ins_stand_verwerfen(i);
    i->ebene = ebene;
    i->phase = INS_PHASE_STEHT;
    i->schritt = INS_SCHRITT_KEINER;
    i->fasern_gemeldet = false;
    if (i->leitung->programm_ausgabe != NULL)
    {
        fflush(i->leitung->programm_ausgabe);
    }
    if (i->leitung->AusgabeAbwarten != NULL)
    {
        i->leitung->AusgabeAbwarten(i->leitung->kontext);
    }
    ins_lauf_melden(i, SPF_INSPEKTOR_STEHT);

    BIS_json_schreiber_t* z = ins_ereignis_anfang(i, "stopped");
    ins_format(z, "\"reason\":\"%s\",\"threadId\":%lld,\"allThreadsStopped\":true", grund, (long long)ebene->faden + 1);
    if (text.größe > 0)
    {
        bis_json_schreiber_cstr(z, ",\"description\":\"Laufzeitfehler\",\"text\":");
        bis_json_schreiber_str(z, text);
    }
    if (haltepunkt > 0)
    {
        ins_format(z, ",\"hitBreakpointIds\":[%d]", haltepunkt);
    }
    ins_ereignis_ende(i);

    while (i->phase == INS_PHASE_STEHT && i->abbruch == 0)
    {
        ins_post(i, true);
    }
    i->phase = INS_PHASE_LÄUFT;
    ins_lauf_melden(i, SPF_INSPEKTOR_LÄUFT);
    i->ebene = NULL;
    i->fehler_steht = false;
    ins_stand_verwerfen(i);
}

// Soll das Programm an diesem Haltepunkt stehen bleiben?
static w32
ins_haltepunkt_gilt(SPF_inspektor_t* i, const SPF_vm_ebene_t* ebene, INS_haltepunkt_t* h)
{
    if (h->bedingung.größe > 0 || h->protokoll.größe > 0)
    {
        ins_stand_verwerfen(i);
        i->ebene = ebene;
        g32 rahmen = ins_rahmen_merken(i, ins_rahmen_bilden(i, ebene, ebene->tiefe));
        BIS_speicher_marke_t marke = bis_speicher_marke(&i->kurz);
        w32 weiter = false;
        if (h->bedingung.größe > 0)
        {
            INS_wert_t wert;
            BIS_text_t fehler = {0};
            if (!ins_auswerten(i, rahmen, h->bedingung, &wert, &fehler) || !ins_als_bool(&wert, &fehler))
            {
                // Lieber anhalten, als einen Tippfehler zu verschweigen
                ins_ausgabe_senden(i, "console", ins_verbinden(i, "Bedingung des Haltepunkts: ", fehler, "\n"));
            }
            else
            {
                weiter = wert.ganz == 0;
            }
        }
        if (!weiter && h->protokoll.größe > 0)
        {
            h->treffer += 1;
            if (h->treffer >= h->treffer_nötig)
            {
                ins_ausgabe_senden(i, "console", ins_protokoll_füllen(i, rahmen, h->protokoll));
            }
            weiter = true;
        }
        i->ebene = NULL;
        ins_stand_verwerfen(i);
        bis_speicher_bis_marke_zurücksetzen(&i->kurz, marke);
        if (weiter)
        {
            return false;
        }
    }
    h->treffer += 1;
    return h->treffer >= h->treffer_nötig;
}

static INS_haltepunkt_t*
ins_haltepunkt_suchen(SPF_inspektor_t* i, g32 pc)
{
    const SPF_ir_ort_t* ort = ins_ort(i, pc);
    for (n64 n = 0; n < bis_sf_anzahl(&i->haltepunkte); ++n)
    {
        INS_haltepunkt_t* h = bis_sf_element(&i->haltepunkte, n);
        if (h->zeile == i->zeilen[pc] && lsp_pfade_gleich(h->pfad, i->pfade[ort->quelle - 1]))
        {
            return h;
        }
    }
    return NULL;
}

static w32
ins_routine_ist_start(const SPF_inspektor_t* i, const SPF_vm_rahmen_t* r)
{
    return r->routine_id == i->start_routine;
}

static w32
ins_schritt_erfüllt(const SPF_inspektor_t* i, const SPF_vm_ebene_t* ebene, g32 pc)
{
    if (i->schritt == INS_SCHRITT_PAUSE)
    {
        return true;
    }
    g32 tiefe = ins_tiefe(ebene);
    if (i->schritt == INS_SCHRITT_EINTRITT)
    {
        return ebene->faden == 0 && tiefe == 0 && ins_routine_ist_start(i, &ebene->rahmen_stapel[ebene->tiefe]);
    }
    if (ebene->faden != i->schritt_faden)
    {
        return false;
    }
    w32 andere_zeile = i->zeilen[pc] != i->schritt_zeile || ins_ort(i, pc)->quelle != i->schritt_quelle;
    switch (i->schritt)
    {
        case INS_SCHRITT_HINEIN: return tiefe != i->schritt_tiefe || andere_zeile;
        case INS_SCHRITT_ÜBER:   return tiefe < i->schritt_tiefe || (tiefe == i->schritt_tiefe && andere_zeile);
        case INS_SCHRITT_HINAUS: return tiefe < i->schritt_tiefe;
        default:                 return false;
    }
}

// Ruft ein Faden der VM an: sperrt und liefert den Inspektor; NULL (ohne Sperre), wenn der Lauf vorbei ist
static SPF_inspektor_t*
ins_anruf_beginnen(void* kontext)
{
    INS_anschluss_t* anschluss = (INS_anschluss_t*)kontext;
    bis_bs_sperre_sperren(&anschluss->sperre);
    SPF_inspektor_t* erg = anschluss->inspektor;
    if (erg == NULL)
    {
        bis_bs_sperre_entsperren(&anschluss->sperre);
    }
    return erg;
}

static void
ins_anruf_beenden(SPF_inspektor_t* i)
{
    bis_bs_sperre_entsperren(&i->anschluss->sperre);
}

static w32
ins_vor_befehl(void* kontext, SPF_vm_ebene_t* ebene)
{
    SPF_inspektor_t* i = ins_anruf_beginnen(kontext);
    if (i == NULL)
    {
        return false;
    }
    if (++i->takt >= INS_POST_TAKT)
    {
        i->takt = 0;
        ins_post(i, false);
    }
    g32 pc = ebene->rahmen_stapel[ebene->tiefe].pc;
    n8 marke = i->marken[pc];
    if ((marke & (INS_MARKE_ANWEISUNG | INS_MARKE_HALTEPUNKT)) != 0 && !i->ohne_halt && i->abbruch == 0)
    {
        INS_haltepunkt_t* h = (marke & INS_MARKE_HALTEPUNKT) != 0 ? ins_haltepunkt_suchen(i, pc) : NULL;
        if (h != NULL && ins_haltepunkt_gilt(i, ebene, h))
        {
            ins_anhalten(i, ebene, "breakpoint", (BIS_text_t){0}, h->kennung);
        }
        else if (i->schritt != INS_SCHRITT_KEINER && ins_schritt_erfüllt(i, ebene, pc))
        {
            const char* grund = i->schritt == INS_SCHRITT_PAUSE ? "pause" :
                i->schritt == INS_SCHRITT_EINTRITT ? "entry" : "step";
            ins_anhalten(i, ebene, grund, (BIS_text_t){0}, 0);
        }
    }
    if ((marke & INS_MARKE_FREMD) != 0)
    {
        // Wartet C, soll die Frage des Programms schon zu lesen sein und danach als Erstes die Post drankommen
        if (i->leitung->programm_ausgabe != NULL)
        {
            fflush(i->leitung->programm_ausgabe);
        }
        i->takt = INS_POST_TAKT;
    }
    w32 weiter = i->abbruch == 0;
    ins_anruf_beenden(i);
    return weiter;
}

static void
ins_fehler(void* kontext, SPF_vm_ebene_t* ebene, BIS_text_t text)
{
    SPF_inspektor_t* i = ins_anruf_beginnen(kontext);
    if (i == NULL)
    {
        return;
    }
    // Danach enden auch die Ebenen darunter und die anderen Fäden mit einem Fehler
    if (i->abbruch == 0 && !i->fehler_gemeldet && !i->ohne_halt)
    {
        i->fehler_gemeldet = true;
        i->fehler_steht = true;
        ins_anhalten(i, ebene, "exception", text, 0);
    }
    ins_anruf_beenden(i);
}

static void
ins_betreten(void* kontext, SPF_vm_ebene_t* ebene)
{
    SPF_inspektor_t* i = ins_anruf_beginnen(kontext);
    if (i == NULL)
    {
        return;
    }
    ebene->unterste->oberste = ebene;
    if (ebene->darunter == NULL)
    {
        ebene->davor = i->letzter_faden;
        if (ebene->davor != NULL) ebene->davor->danach = ebene;
        else i->erster_faden = ebene;
        i->letzter_faden = ebene;
    }
    ins_anruf_beenden(i);
}

static void
ins_verlassen(void* kontext, SPF_vm_ebene_t* ebene)
{
    SPF_inspektor_t* i = ins_anruf_beginnen(kontext);
    if (i == NULL)
    {
        return;
    }
    ebene->unterste->oberste = ebene->darunter;
    if (ebene->darunter == NULL)
    {
        if (ebene->davor != NULL) ebene->davor->danach = ebene->danach;
        else i->erster_faden = ebene->danach;
        if (ebene->danach != NULL) ebene->danach->davor = ebene->davor;
        else i->letzter_faden = ebene->davor;
    }
    ins_anruf_beenden(i);
}

// Die oberste Ebene des Fadens oder der Faser; NULL: gibt es nicht oder nicht mehr
static const SPF_vm_ebene_t*
ins_faden_suchen(const SPF_inspektor_t* i, g64 kennung)
{
    for (const SPF_vm_ebene_t* e = i->erster_faden; e != NULL; e = e->danach)
    {
        if ((g64)e->faden == kennung)
        {
            return e->oberste;
        }
    }
    return NULL;
}

// --- Haltepunkte ---

// Befehle ohne eigenes Verhalten im Quelltext: Platz für Variablen, Parameter und Sprünge am Blockende
static w32
ins_ist_anweisung(const SPF_inspektor_t* i, n64 pc, const SPF_ir_ort_t* deklaration)
{
    const SPF_vm_befehl_t* b = bis_sf_element(&i->prog->befehle, pc);
    const SPF_ir_ort_t* ort = ins_ort(i, (g32)pc);
    return ort->quelle > 0 && b->op != SPF_IR_OP_ALLOKA && b->op != SPF_IR_OP_PARAMETER && b->op != SPF_IR_OP_SPRUNG &&
        !(ort->quelle == deklaration->quelle && ort->versatz == deklaration->versatz);
}

// Auch die eingebauten Befehle, die auf andere warten
static w32
ins_ruft_fremd(const SPF_inspektor_t* i, n64 pc)
{
    const SPF_vm_befehl_t* b = bis_sf_element(&i->prog->befehle, pc);
    if (b->op == SPF_IR_OP_ADRESSE_WARTEN || b->op == SPF_IR_OP_FADEN_WARTEN || b->op == SPF_IR_OP_FASER_DIENST)
    {
        return true;
    }
    return b->op == SPF_IR_OP_AUFRUF && (n64)b->imm_ganz < bis_sf_anzahl(&i->prog->routinen) &&
        ((const SPF_vm_routine_t*)bis_sf_element(&i->prog->routinen, (n64)b->imm_ganz))->ist_fremd;
}

static BIS_text_t
ins_pfad_vervollständigen(SPF_inspektor_t* i, BIS_text_t pfad)
{
    char voll[4096];
    BIS_text_t erg = ins_text_kopieren(&i->punkte, pfad);
    return bis_bs_vollständiger_pfad(erg.daten, voll, (g64)sizeof(voll))
        ? ins_text_kopieren(&i->punkte, bis_text(voll)) : erg;
}

// Vergrößert `alt` auf `platz` Elemente; der alte Platz bleibt in der Arena liegen
static void*
ins_vergrößern(SPF_inspektor_t* i, const void* alt, n64 anzahl, n64 platz, size_t größe)
{
    void* erg = i->dauer.Anfordern(&i->dauer, (g64)(platz * größe));
    memset(erg, 0, (size_t)(platz * größe));
    if (anzahl > 0)
    {
        memcpy(erg, alt, (size_t)(anzahl * größe));
    }
    return erg;
}

// Trägt zu allem, was seit dem letzten Mal im Programm dazugekommen ist, Zeilen, Marken und Pfade ein
static void
ins_befehle_vermessen(SPF_inspektor_t* i)
{
    SPF_ir_modul_t* modul = i->prog->modul;
    n64 befehle = bis_sf_anzahl(&i->prog->befehle);
    if (befehle > i->befehle_platz)
    {
        i->befehle_platz = befehle + befehle / 2;
        i->marken = ins_vergrößern(i, i->marken, i->befehle, i->befehle_platz, sizeof(*i->marken));
        i->zeilen = ins_vergrößern(i, i->zeilen, i->befehle, i->befehle_platz, sizeof(*i->zeilen));
    }
    n64 pc = i->befehle;
    i->befehle = befehle;
    for (; pc < befehle; ++pc)
    {
        g32 spalte = 0;
        spf_ir_ort_auflösen(modul, *ins_ort(i, (g32)pc), &i->zeilen[pc], &spalte);
    }
    for (; i->routinen < bis_sf_anzahl(&i->prog->routinen); ++i->routinen)
    {
        const SPF_vm_routine_t* r = bis_sf_element(&i->prog->routinen, i->routinen);
        const SPF_ir_routine_t* ir = bis_sf_element(&modul->routinen, i->routinen);
        for (g32 k = r->code_start; k < r->code_start + r->code_anzahl; ++k)
        {
            i->marken[k] = (n8)((ins_ist_anweisung(i, (n64)k, &ir->ort) ? INS_MARKE_ANWEISUNG : 0) |
                (ins_ruft_fremd(i, (n64)k) ? INS_MARKE_FREMD : 0));
        }
    }

    n64 quellen = bis_sf_anzahl(&modul->quellen);
    if (quellen > i->quellen_platz)
    {
        i->quellen_platz = quellen + quellen / 2 + 8;
        i->pfade = ins_vergrößern(i, i->pfade, i->quellen, i->quellen_platz, sizeof(*i->pfade));
    }
    for (; i->quellen < quellen; ++i->quellen)
    {
        i->pfade[i->quellen] = ins_pfad_vervollständigen(i, bis_sf_element(&modul->quellen, i->quellen)->name);
    }
}

static void
ins_programm_vermessen(SPF_inspektor_t* i)
{
    const SPF_vm_routine_t* start = bis_tabelle_suchen(i->prog->routinen_nach_name, bis_text((char*)i->bau.start));
    i->start_routine = start != NULL ? start->id : i->prog->haupt_routine_id;
    ins_befehle_vermessen(i);
}

// Die erste Zeile ab `zeile`, in der dort eine Anweisung steht; 0: keine
static g32
ins_zeile_mit_anweisung(const SPF_inspektor_t* i, BIS_text_t pfad, g32 zeile)
{
    g32 erg = 0;
    g32 quelle = 0; // zuletzt verglichene, damit nicht jeder Befehl Pfade vergleicht
    w32 passt = false;
    for (n64 pc = 0; pc < i->befehle; ++pc)
    {
        if ((i->marken[pc] & INS_MARKE_ANWEISUNG) == 0 || i->zeilen[pc] < zeile || (erg != 0 && i->zeilen[pc] >= erg))
        {
            continue;
        }
        g32 q = ins_ort(i, (g32)pc)->quelle;
        if (q != quelle)
        {
            quelle = q;
            passt = lsp_pfade_gleich(pfad, i->pfade[q - 1]);
        }
        erg = passt ? i->zeilen[pc] : erg;
    }
    return erg;
}

// Hält je Routine am ersten Befehl der Zeile und überall, wo dieselbe Anweisung noch einmal beginnt (der Rumpf von
// `final` steht an jedem Ausgang), aber nicht bei jeder Rückkehr aus einem Aufruf in ihr
static void
ins_haltepunkt_marken_setzen(SPF_inspektor_t* i, const INS_haltepunkt_t* h)
{
    for (n64 n = 0; n < bis_sf_anzahl(&i->prog->routinen) && h->zeile > 0; ++n)
    {
        const SPF_vm_routine_t* r = bis_sf_element(&i->prog->routinen, n);
        g32 erste = -1;
        g32 vorige_zeile = 0;
        for (g32 pc = r->code_start; pc < r->code_start + r->code_anzahl; ++pc)
        {
            if ((i->marken[pc] & INS_MARKE_ANWEISUNG) == 0)
            {
                continue;
            }
            const SPF_ir_ort_t* ort = ins_ort(i, pc);
            w32 beginnt = i->zeilen[pc] == h->zeile && vorige_zeile != h->zeile;
            vorige_zeile = i->zeilen[pc];
            if (beginnt && lsp_pfade_gleich(h->pfad, i->pfade[ort->quelle - 1]) &&
                (erste < 0 || erste == ort->versatz))
            {
                erste = ort->versatz;
                i->marken[pc] |= INS_MARKE_HALTEPUNKT;
            }
        }
    }
}

static void
ins_haltepunkt_schreiben(BIS_json_schreiber_t* z, const INS_haltepunkt_t* h, w32 bekannt)
{
    ins_format(z, "{\"id\":%d,\"verified\":%s", h->kennung, bekannt && h->zeile > 0 ? "true" : "false");
    if (h->zeile > 0)
    {
        ins_format(z, ",\"line\":%d", h->zeile);
    }
    else if (bekannt)
    {
        bis_json_schreiber_cstr(z, ",\"message\":\"Hier steht keine Anweisung, die das Programm ausführt\"");
    }
    bis_json_schreiber_zeichen(z, '}');
}

// Ersetzt alle Haltepunkte einer Datei
static void
ins_haltepunkte_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    BIS_text_t pfad = ins_pfad_vervollständigen(
        i, bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(argumente, "source"), "path")));
    const BIS_json_wert_t* liste = bis_json_objekt_feld(argumente, "breakpoints");

    BIS_SegmentFeld(INS_haltepunkt_t) alle;
    bis_sf_init(&alle);
    for (n64 n = 0; n < bis_sf_anzahl(&i->haltepunkte); ++n)
    {
        INS_haltepunkt_t h = bis_sf_wert(&i->haltepunkte, n);
        if (!lsp_pfade_gleich(h.pfad, pfad))
        {
            bis_sf_hinzufügen(&i->punkte, &alle, h);
        }
    }
    n64 erster_neuer = bis_sf_anzahl(&alle);
    for (g64 n = 0; n < bis_json_feld_anzahl(liste); ++n)
    {
        const BIS_json_wert_t* eintrag = bis_json_feld_element(liste, n);
        BIS_text_t treffer = bis_json_text_wert(bis_json_objekt_feld(eintrag, "hitCondition"));
        INS_haltepunkt_t h = {
            .kennung = ++i->nächste_kennung,
            .pfad = pfad,
            .zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(eintrag, "line"), 0),
            .bedingung = ins_text_kopieren(&i->punkte, bis_json_text_wert(bis_json_objekt_feld(eintrag, "condition"))),
            .protokoll = ins_text_kopieren(&i->punkte, bis_json_text_wert(bis_json_objekt_feld(eintrag, "logMessage"))),
            .treffer_nötig = treffer.größe > 0 ? strtoll(ins_text_kopieren(&i->kurz, treffer).daten, NULL, 10) : 0,
        };
        h.zeile = i->prog != NULL ? ins_zeile_mit_anweisung(i, h.pfad, h.zeile) : h.zeile;
        bis_sf_hinzufügen(&i->punkte, &alle, h);
    }
    bis_sf_init(&i->haltepunkte);
    for (n64 n = 0; n < bis_sf_anzahl(&alle); ++n)
    {
        bis_sf_hinzufügen(&i->punkte, &i->haltepunkte, bis_sf_wert(&alle, n));
    }

    for (n64 pc = 0; pc < i->befehle; ++pc)
    {
        i->marken[pc] &= (n8)~INS_MARKE_HALTEPUNKT;
    }
    for (n64 n = 0; n < bis_sf_anzahl(&i->haltepunkte) && i->prog != NULL; ++n)
    {
        ins_haltepunkt_marken_setzen(i, bis_sf_element(&i->haltepunkte, n));
    }

    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    bis_json_schreiber_cstr(z, "\"breakpoints\":[");
    for (n64 n = erster_neuer; n < bis_sf_anzahl(&i->haltepunkte); ++n)
    {
        if (n > erster_neuer) bis_json_schreiber_zeichen(z, ',');
        ins_haltepunkt_schreiben(z, bis_sf_element(&i->haltepunkte, n), i->prog != NULL);
    }
    bis_json_schreiber_zeichen(z, ']');
    ins_antwort_ende(i);
}

#include "spf/inspektor_aufruf.c"

// --- Übersetzen ---

static void
ins_diagnose_melden(void* kontext, SPF_meldung_t* m)
{
    SPF_inspektor_t* i = (SPF_inspektor_t*)kontext;
    BIS_json_schreiber_t z;
    bis_json_schreiber_init(&z, i->bs);
    BIS_text_t datei = spf_stelle_datei(&m->spanne.von);
    if (datei.daten != NULL && spf_stelle_text(&m->spanne.von).daten != NULL)
    {
        SPF_quelle_position_t pos = spf_quelle_position_aus_text(spf_stelle_text(&m->spanne.von), m->spanne.von.versatz);
        bis_json_schreiber_roh(&z, datei.daten, datei.größe);
        ins_format(&z, ":%d:%d: ", pos.zeile, pos.spalte_utf8);
    }
    if (m->fehler != NULL)
    {
        ins_format(&z, "[E%04d] %s: ", m->fehler->kennung, spf_diagnostik_schwere_name(m->fehler->schwere));
        bis_json_schreiber_roh(&z, m->fehler->text.daten, m->fehler->text.größe);
    }
    bis_json_schreiber_zeichen(&z, '\n');
    ins_ausgabe_senden(i, "stderr", bis_json_schreiber_text(&z));
    bis_json_schreiber_zerstören(&z);
}

// Programmname und Argumente, jedes mit Nullbyte (SPF_backend_optionen_t.argumente)
static BIS_text_t
ins_argumente_bilden(SPF_inspektor_t* i, BIS_text_t programm, const BIS_json_wert_t* liste)
{
    g64 größe = programm.größe + 1;
    for (g64 n = 0; n < bis_json_feld_anzahl(liste); ++n)
    {
        größe += bis_json_text_wert(bis_json_feld_element(liste, n)).größe + 1;
    }
    char* daten = (char*)i->dauer.Anfordern(&i->dauer, größe);
    memset(daten, 0, (size_t)größe);
    memcpy(daten, programm.daten, (size_t)programm.größe);
    g64 stelle = programm.größe + 1;
    for (g64 n = 0; n < bis_json_feld_anzahl(liste); ++n)
    {
        BIS_text_t a = bis_json_text_wert(bis_json_feld_element(liste, n));
        memcpy(daten + stelle, a.daten, (size_t)a.größe);
        stelle += a.größe + 1;
    }
    return (BIS_text_t){ .daten = daten, .größe = größe, .länge = größe };
}

static g32
ins_modus_lesen(BIS_text_t name, g32 sonst)
{
    static const struct { const char* name; g32 modus; } modi[] = {
        { "debug", SPF_SICHERHEIT_DEBUG }, { "sicher", SPF_SICHERHEIT_RELEASE_SICHER },
        { "schnell", SPF_SICHERHEIT_RELEASE_SCHNELL }, { "klein", SPF_SICHERHEIT_RELEASE_KLEIN },
    };
    for (n64 n = 0; n < sizeof(modi) / sizeof(modi[0]); ++n)
    {
        if (bis_text_ist_gleich(name, bis_text((char*)modi[n].name)))
        {
            return modi[n].modus;
        }
    }
    return sonst;
}

static void
ins_starten_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    if (i->phase != INS_PHASE_LEER)
    {
        ins_ablehnen(i, anfrage, bis_text("Es läuft schon ein Programm"));
        return;
    }
    BIS_text_t programm = bis_json_text_wert(bis_json_objekt_feld(argumente, "program"));
    if (programm.größe <= 0 && i->vorgabe->programm != NULL)
    {
        programm = bis_text((char*)i->vorgabe->programm);
    }
    if (programm.größe <= 0)
    {
        ins_ablehnen(i, anfrage, bis_text("`program` fehlt: welche Datei soll laufen?"));
        return;
    }
    programm = ins_text_kopieren(&i->dauer, programm);
    BIS_text_t start = bis_json_text_wert(bis_json_objekt_feld(argumente, "start"));
    BIS_text_t eingabe = bis_json_text_wert(bis_json_objekt_feld(argumente, "eingabe"));
    w32 ohne_fremd = i->vorgabe->ohne_fremd || bis_json_bool_wert(bis_json_objekt_feld(argumente, "ohneFremd"), false);

    i->schöpfer.sicherheits_modus = ins_modus_lesen(
        bis_json_text_wert(bis_json_objekt_feld(argumente, "modus")), i->vorgabe->sicherheits_modus);
    if (i->einstellungen.werkbank == NULL)
    {
        FILE* aus = i->leitung->programm_ausgabe;
        SPF_werkbank_dienst_t* dienst = spf_werkbank_dienst_erstellen(&i->dauer);
        spf_werkbank_dienst_init(&i->dauer, dienst, i->bs, aus, aus);
        dienst->erweiterungen = i->vorgabe->erweiterungen;
        i->einstellungen.werkbank = &dienst->dienst;
    }
    i->einstellungen.argumente = ins_argumente_bilden(i, programm, bis_json_objekt_feld(argumente, "args"));
    i->einstellungen.start = start.größe > 0 ? ins_text_kopieren(&i->dauer, start).daten : NULL;
    i->einstellungen.opt = -1;
    i->einstellungen.inspektion = true;
    i->einstellungen.programm_ausgabe = i->leitung->programm_ausgabe;
    i->einstellungen.fremd = ohne_fremd ? NULL : spf_fremd_erstellen(&i->dauer);
    i->einstellungen.zuschauer = &i->anschluss->zuschauer;
    i->einstellungen.Melden = ins_diagnose_melden;
    i->einstellungen.melden_kontext = i;

    i->bau = spf_bau_übersetzen(&i->schöpfer, &i->einstellungen, programm, NULL);
    if (i->bau.art != SPF_BAU_BEREIT)
    {
        ins_ablehnen(i, anfrage, i->bau.meldung.größe > 0 ? i->bau.meldung
            : bis_text("Das Programm lässt sich nicht übersetzen, siehe Ausgabe"));
        return;
    }
    if (eingabe.größe > 0 && (i->leitung->EingabeAusDatei == NULL ||
        !i->leitung->EingabeAusDatei(i->leitung->kontext, ins_text_kopieren(&i->kurz, eingabe).daten)))
    {
        ins_ablehnen(i, anfrage, ins_verbinden(i, "Die Datei für die Eingabe lässt sich nicht öffnen: ", eingabe, ""));
        return;
    }
    i->prog = (SPF_vm_programm_t*)i->bau.artefakt;
    ins_programm_vermessen(i);
    i->ohne_halt = bis_json_bool_wert(bis_json_objekt_feld(argumente, "noDebug"), false);
    i->phase = INS_PHASE_BEREIT;
    i->schritt = bis_json_bool_wert(bis_json_objekt_feld(argumente, "stopOnEntry"), false)
        ? INS_SCHRITT_EINTRITT : INS_SCHRITT_KEINER;
    ins_antwort_leer(i, anfrage);
    // Ab jetzt schickt der Editor seine Haltepunkte; sie lassen sich sofort zuordnen
    ins_ereignis_anfang(i, "initialized");
    ins_ereignis_ende(i);
}

// --- Anfragen ---

static void
ins_fähigkeiten_schreiben(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage)
{
    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    bis_json_schreiber_cstr(z,
        "\"supportsConfigurationDoneRequest\":true,"
        "\"supportsConditionalBreakpoints\":true,"
        "\"supportsHitConditionalBreakpoints\":true,"
        "\"supportsLogPoints\":true,"
        "\"supportsEvaluateForHovers\":true,"
        "\"supportsSetVariable\":true,"
        "\"supportsTerminateRequest\":true,"
        "\"supportsVariablePaging\":true");
    ins_antwort_ende(i);
}

static void
ins_fäden_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage)
{
    // Die Faser, die angehalten hat, ist immer dabei, sonst fände der Editor sie nicht
    n64 fasern = 0;
    n64 platz = INS_FASERN_HÖCHSTENS - (i->ebene != NULL && i->ebene->ist_faser ? 1 : 0);
    for (const SPF_vm_ebene_t* e = i->erster_faden; e != NULL; e = e->danach)
    {
        fasern += e->ist_faser ? 1 : 0;
    }
    if (fasern > INS_FASERN_HÖCHSTENS && i->phase == INS_PHASE_STEHT && !i->fasern_gemeldet)
    {
        i->fasern_gemeldet = true;
        char text[160];
        snprintf(text, sizeof(text), "Es gibt gerade %llu Fasern, die Liste nennt %d davon\n",
            (unsigned long long)fasern, INS_FASERN_HÖCHSTENS);
        ins_ausgabe_senden(i, "console", bis_text(text));
    }

    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    bis_json_schreiber_cstr(z, "\"threads\":[{\"id\":1,\"name\":\"Hauptfaden\"}");
    for (const SPF_vm_ebene_t* e = i->erster_faden; e != NULL; e = e->danach)
    {
        w32 steht_hier = i->ebene != NULL && i->ebene->unterste == e;
        if (e->faden == 0 || (e->ist_faser && !steht_hier && platz == 0))
        {
            continue;
        }
        platz -= e->ist_faser && !steht_hier ? 1 : 0;
        ins_format(z, ",{\"id\":%lld,\"name\":\"%s %lld\"}", (long long)e->faden + 1,
            e->ist_faser ? "Faser" : "Faden", (long long)e->faden);
    }
    bis_json_schreiber_zeichen(z, ']');
    ins_antwort_ende(i);
}

static void
ins_stapel_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    g64 kennung = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "threadId"), 1) - 1;
    g64 start = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "startFrame"), 0);
    g64 anzahl = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "levels"), 0);
    const SPF_vm_ebene_t* ebene = ins_faden_suchen(i, kennung);

    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    bis_json_schreiber_cstr(z, "\"stackFrames\":[");
    g64 nummer = 0;
    g64 geschrieben = 0;
    for (; ebene != NULL; ebene = ebene->darunter)
    {
        for (g32 tiefe = ebene->tiefe; tiefe >= 0; --tiefe, ++nummer)
        {
            if (nummer < start || (anzahl > 0 && geschrieben >= anzahl))
            {
                continue;
            }
            INS_rahmen_t r = ins_rahmen_bilden(i, ebene, tiefe);
            const SPF_vm_routine_t* routine = bis_sf_element(&i->prog->routinen, (n64)r.rahmen->routine_id);
            ins_format(z, "%s{\"id\":%d,\"name\":", geschrieben > 0 ? "," : "", ins_rahmen_merken(i, r));
            bis_json_schreiber_str(z, spf_ir_kurzname(routine->name));
            geschrieben += 1;

            const SPF_ir_ort_t* ort = ins_ort(i, r.pc);
            g32 zeile = 0;
            g32 spalte = 0;
            if (spf_ir_ort_auflösen(i->prog->modul, *ort, &zeile, &spalte) != NULL)
            {
                BIS_text_t pfad = i->pfade[ort->quelle - 1];
                bis_json_schreiber_cstr(z, ",\"source\":{\"name\":");
                bis_json_schreiber_str(z, bis_bs_pfad_dateiname(pfad));
                bis_json_schreiber_cstr(z, ",\"path\":");
                bis_json_schreiber_str(z, pfad);
                bis_json_schreiber_zeichen(z, '}');
            }
            else
            {
                bis_json_schreiber_cstr(z, ",\"presentationHint\":\"subtle\"");
            }
            ins_format(z, ",\"line\":%d,\"column\":%d}", zeile, spalte);
        }
    }
    ins_format(z, "],\"totalFrames\":%lld", (long long)nummer);
    ins_antwort_ende(i);
}

static void
ins_bereiche_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    g64 rahmen = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "frameId"), 0);
    if (ins_rahmen_suchen(i, rahmen) == NULL)
    {
        ins_ablehnen(i, anfrage, bis_text("Diesen Aufruf gibt es nicht mehr"));
        return;
    }
    g32 lokale = ins_verweis_anlegen(i, (INS_verweis_t){ .art = INS_VERWEIS_LOKALE, .rahmen = (g32)rahmen });
    w32 hat_globale = false;
    for (n64 n = 0; n < bis_sf_anzahl(&i->prog->modul->globale) && !hat_globale; ++n)
    {
        const SPF_ir_global_t* g = bis_sf_element(&i->prog->modul->globale, n);
        hat_globale = g->datentyp != NULL && ins_name_sichtbar(spf_ir_kurzname(g->name));
    }
    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    ins_format(z, "\"scopes\":[{\"name\":\"Lokal\",\"presentationHint\":\"locals\",\"variablesReference\":%d,"
        "\"expensive\":false}", lokale);
    if (hat_globale)
    {
        g32 globale = ins_verweis_anlegen(i, (INS_verweis_t){ .art = INS_VERWEIS_GLOBALE, .rahmen = (g32)rahmen });
        ins_format(z, ",{\"name\":\"Global\",\"variablesReference\":%d,\"expensive\":true}", globale);
    }
    bis_json_schreiber_zeichen(z, ']');
    ins_antwort_ende(i);
}

static void
ins_auswerten_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    BIS_text_t ausdruck = bis_json_text_wert(bis_json_objekt_feld(argumente, "expression"));
    g64 rahmen = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "frameId"), 0);
    if (ins_rahmen_suchen(i, rahmen) == NULL)
    {
        // Ohne Angabe gilt die Stelle, an der das Programm steht
        rahmen = ins_rahmen_merken(i, ins_rahmen_bilden(i, i->ebene, i->ebene->tiefe));
    }
    INS_wert_t wert;
    BIS_text_t fehler = {0};
    // Nur mit der Maus auf etwas zu zeigen, darf das Programm nicht verändern
    i->ohne_aufrufe = bis_text_ist_gleich(
        bis_json_text_wert(bis_json_objekt_feld(argumente, "context")), bis_text("hover"));
    w32 gelungen = ins_auswerten(i, (g32)rahmen, ausdruck, &wert, &fehler);
    i->ohne_aufrufe = false;
    if (!gelungen)
    {
        ins_ablehnen(i, anfrage, fehler);
        return;
    }
    BIS_json_schreiber_t* z = ins_antwort_anfang(i, anfrage);
    if (wert.art == INS_WERT_STELLE)
    {
        // Ohne Ausdruck lassen sich die Felder ansehen, aber nicht einzeln neu auswerten oder ändern
        ins_wert_felder_schreiben(i, "result", (g32)rahmen, wert.datentyp, wert.adresse,
            wert.mit_aufruf ? (BIS_text_t){0} : ins_text_kopieren(&i->stand, ausdruck));
    }
    else
    {
        BIS_json_schreiber_t puffer;
        bis_json_schreiber_init(&puffer, i->bs);
        ins_rechenwert_schreiben(&puffer, &wert);
        ins_text_feld_schreiben(z, "result", &puffer);
        bis_json_schreiber_zerstören(&puffer);
        bis_json_schreiber_cstr(z, ",\"variablesReference\":0");
    }
    ins_antwort_ende(i);
}

static void
ins_setzen_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente)
{
    g64 nummer = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "variablesReference"), 0);
    if (nummer < 1 || (n64)nummer > bis_sf_anzahl(&i->verweise))
    {
        ins_ablehnen(i, anfrage, bis_text("Diese Variable gibt es nicht mehr"));
        return;
    }
    INS_verweis_t verweis = bis_sf_wert(&i->verweise, (n64)nummer - 1);
    BIS_text_t name = bis_json_text_wert(bis_json_objekt_feld(argumente, "name"));
    INS_kinder_t k = { .i = i, .rahmen = verweis.rahmen, .ausdruck = verweis.ausdruck };
    w32 benannt = verweis.art == INS_VERWEIS_LOKALE || verweis.art == INS_VERWEIS_GLOBALE;
    BIS_text_t ziel_ausdruck = benannt ? name
        : name.größe > 0 && name.daten[0] == '[' ? ins_ausdruck_bilden(&k, "", "", name, "")
        : bis_text_ist_gleich(name, bis_text("*")) ? ins_ausdruck_bilden(&k, "(*", ")", bis_text(""), "")
        : ins_ausdruck_bilden(&k, "", "/", name, "");

    INS_wert_t ziel;
    INS_wert_t wert;
    BIS_text_t fehler = bis_text("Dieser Wert lässt sich nicht ändern");
    // Erst der Wert: Ein Aufruf darin kann das Ziel verschieben
    if (ziel_ausdruck.größe <= 0 ||
        !ins_auswerten(i, verweis.rahmen, bis_json_text_wert(bis_json_objekt_feld(argumente, "value")), &wert, &fehler) ||
        !ins_auswerten(i, verweis.rahmen, ziel_ausdruck, &ziel, &fehler) ||
        !ins_zuweisen(i, &ziel, &wert, &fehler))
    {
        ins_ablehnen(i, anfrage, fehler);
        return;
    }
    ins_antwort_anfang(i, anfrage);
    ins_wert_felder_schreiben(i, "value", verweis.rahmen, ziel.datentyp, ziel.adresse, ziel_ausdruck);
    ins_antwort_ende(i);
}

static void
ins_weiter_behandeln(
    SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente, INS_schritt_e schritt)
{
    // Ein Schritt gilt dem genannten Faden; die anderen laufen derweil weiter
    g64 kennung = bis_json_ganz_wert(bis_json_objekt_feld(argumente, "threadId"), (g64)i->ebene->faden + 1) - 1;
    const SPF_vm_ebene_t* ebene = ins_faden_suchen(i, kennung);
    ebene = ebene != NULL ? ebene : i->ebene;
    g32 pc = ins_rahmen_bilden(i, ebene, ebene->tiefe).pc;
    i->schritt = schritt;
    i->schritt_faden = ebene->faden;
    i->schritt_tiefe = ins_tiefe(ebene);
    i->schritt_zeile = i->zeilen[pc];
    i->schritt_quelle = ins_ort(i, pc)->quelle;
    ins_antwort_anfang(i, anfrage);
    if (schritt == INS_SCHRITT_KEINER)
    {
        bis_json_schreiber_cstr(&i->antwort, "\"allThreadsContinued\":true");
    }
    ins_antwort_ende(i);
    i->phase = INS_PHASE_LÄUFT;
}

static void
ins_anfrage_behandeln(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage)
{
    static const struct { const char* name; INS_schritt_e schritt; } weiter[] = {
        { "continue", INS_SCHRITT_KEINER }, { "next", INS_SCHRITT_ÜBER },
        { "stepIn", INS_SCHRITT_HINEIN }, { "stepOut", INS_SCHRITT_HINAUS },
    };
    static const struct
    {
        const char* name;
        void (*Behandeln)(SPF_inspektor_t* i, const BIS_json_wert_t* anfrage, const BIS_json_wert_t* argumente);
    } im_stand[] = {
        { "stackTrace", ins_stapel_behandeln }, { "scopes", ins_bereiche_behandeln },
        { "variables", ins_variablen_behandeln }, { "evaluate", ins_auswerten_behandeln },
        { "setVariable", ins_setzen_behandeln },
    };
    BIS_text_t name = bis_json_text_wert(bis_json_objekt_feld(anfrage, "command"));
    const BIS_json_wert_t* argumente = bis_json_objekt_feld(anfrage, "arguments");
#define INS_IST(Name) bis_text_ist_gleich(name, bis_text(Name))

    if (INS_IST("initialize"))
    {
        ins_fähigkeiten_schreiben(i, anfrage);
    }
    else if (INS_IST("launch"))
    {
        ins_starten_behandeln(i, anfrage, argumente);
    }
    else if (INS_IST("setBreakpoints"))
    {
        ins_haltepunkte_behandeln(i, anfrage, argumente);
    }
    else if (INS_IST("setExceptionBreakpoints"))
    {
        ins_antwort_leer(i, anfrage); // bei einem Laufzeitfehler steht das Programm immer
    }
    else if (INS_IST("configurationDone"))
    {
        i->startbereit = true;
        ins_antwort_leer(i, anfrage);
    }
    else if (INS_IST("threads"))
    {
        ins_fäden_behandeln(i, anfrage);
    }
    else if (INS_IST("pause"))
    {
        i->schritt = i->phase == INS_PHASE_LÄUFT ? INS_SCHRITT_PAUSE : i->schritt;
        ins_antwort_leer(i, anfrage);
    }
    else if (INS_IST("disconnect") || INS_IST("terminate"))
    {
        i->getrennt = i->getrennt || INS_IST("disconnect");
        i->abbruch = 1;
        ins_antwort_leer(i, anfrage);
    }
    else
    {
        for (n64 n = 0; n < sizeof(weiter) / sizeof(weiter[0]); ++n)
        {
            if (INS_IST((char*)weiter[n].name) && i->phase == INS_PHASE_STEHT)
            {
                ins_weiter_behandeln(i, anfrage, argumente, weiter[n].schritt);
                return;
            }
        }
        for (n64 n = 0; n < sizeof(im_stand) / sizeof(im_stand[0]); ++n)
        {
            if (INS_IST((char*)im_stand[n].name) && i->phase == INS_PHASE_STEHT)
            {
                im_stand[n].Behandeln(i, anfrage, argumente);
                return;
            }
        }
        ins_ablehnen(i, anfrage, i->phase == INS_PHASE_STEHT
            ? bis_text("Diese Anfrage kennt der Inspektor nicht") : bis_text("Das Programm steht gerade nicht"));
    }
#undef INS_IST
}

// Bearbeitet die nächste Nachricht, ohne `warten` alle, die schon da sind
static void
ins_post(SPF_inspektor_t* i, w32 warten)
{
    BIS_text_t nachricht;
    w32 zu = false;
    while (i->leitung->Lesen(i->leitung->kontext, warten, &nachricht, &zu))
    {
        BIS_speicher_marke_t marke = bis_speicher_marke(&i->kurz);
        w32 ok = false;
        BIS_json_wert_t* anfrage = bis_json_parsen(&i->kurz, nachricht, &ok);
        if (ok && bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(anfrage, "type")), bis_text("request")))
        {
            ins_anfrage_behandeln(i, anfrage);
        }
        bis_speicher_bis_marke_zurücksetzen(&i->kurz, marke);
        if (warten)
        {
            return;
        }
    }
    if (zu)
    {
        i->getrennt = true;
        i->abbruch = 1;
    }
}

// Liest Anfragen, wenn die VM es nicht tut, weil alle Fäden und Fasern warten. Kommt danach keiner zu einem Befehl, hält er
// selbst an oder bricht ab. Alles unter der Sperre des Anschlusses, wie die Fäden der VM auch
static void
ins_wächter(void* kontext)
{
    SPF_inspektor_t* i = (SPF_inspektor_t*)kontext;
    n64 stand = 0;
    n64 offen_seit_ns = 0; // 0: keine Pause und kein Ende steht aus
    w32 abgebrochen = false;
    for (;;)
    {
        if (offen_seit_ns == 0)
        {
            stand = i->leitung->Warten(i->leitung->kontext, stand);
        }
        else
        {
            bis_bs_schlafen_ms(INS_WÄCHTER_TAKT_MS);
        }
        if (__atomic_load_n(&i->wächter_ende, __ATOMIC_ACQUIRE) != 0)
        {
            return;
        }

        bis_bs_sperre_sperren(&i->anschluss->sperre);
        if (i->abbruch == 0 || !i->getrennt)
        {
            ins_post(i, false);
        }
        w32 offen = i->abbruch != 0 || (i->schritt == INS_SCHRITT_PAUSE && !i->ohne_halt);
        n64 jetzt_ns = bis_bs_zeit_ns(&i->bs);
        offen_seit_ns = !offen ? 0 : offen_seit_ns == 0 ? jetzt_ns : offen_seit_ns;
        w32 fällig = offen && jetzt_ns - offen_seit_ns >= INS_WÄCHTER_GEDULD_NS;
        // Der Hauptfaden ist der älteste. Vor und nach ihm läuft nichts, was sich anhalten ließe
        const SPF_vm_ebene_t* ebene = i->erster_faden != NULL ? i->erster_faden->oberste : NULL;
        if (fällig && ebene != NULL && i->abbruch == 0)
        {
            i->im_warten = true;
            ins_anhalten(i, ebene, "pause", (BIS_text_t){0}, 0);
            i->im_warten = false;
            offen_seit_ns = i->abbruch != 0 ? jetzt_ns : 0;
        }
        else if (fällig && ebene != NULL && !abgebrochen)
        {
            abgebrochen = true;
            spf_vm_ebene_abbrechen(ebene);
        }
        w32 aufgeben = i->getrennt && offen && jetzt_ns - offen_seit_ns >= INS_TRENNEN_GEDULD_NS;
        bis_bs_sperre_entsperren(&i->anschluss->sperre);
        if (aufgeben && i->leitung->Aufgeben != NULL)
        {
            i->leitung->Aufgeben(i->leitung->kontext);
        }
    }
}

static void
ins_programm_ausführen(SPF_inspektor_t* i)
{
    i->phase = INS_PHASE_LÄUFT;
    ins_lauf_melden(i, SPF_INSPEKTOR_LÄUFT);
    w32 bewacht = i->leitung->Warten != NULL && bis_bs_faden_starten(&i->wächter, ins_wächter, i);
    SPF_backend_ergebnis_t lauf = spf_bau_ausführen(&i->schöpfer, &i->einstellungen, &i->bau, false);
    if (bewacht)
    {
        __atomic_store_n(&i->wächter_ende, 1, __ATOMIC_RELEASE);
        i->leitung->Anstoßen(i->leitung->kontext);
        bis_bs_faden_warten(&i->wächter);
    }
    // Steht ein aufgegebener Faden noch an einem Haltepunkt, wartet das, bis es dort weitergeht
    bis_bs_sperre_sperren(&i->anschluss->sperre);
    i->anschluss->inspektor = NULL;
    bis_bs_sperre_entsperren(&i->anschluss->sperre);
    i->phase = INS_PHASE_FERTIG;
    ins_lauf_melden(i, SPF_INSPEKTOR_STEHT);
    if (i->leitung->programm_ausgabe != NULL)
    {
        fflush(i->leitung->programm_ausgabe);
    }
    if (i->leitung->ProgrammFertig != NULL)
    {
        i->leitung->ProgrammFertig(i->leitung->kontext);
    }
    if (!lauf.erfolgreich && i->abbruch == 0)
    {
        BIS_json_schreiber_t z;
        bis_json_schreiber_init(&z, i->bs);
        bis_json_schreiber_cstr(&z, "Laufzeitfehler: ");
        bis_json_schreiber_roh(&z, lauf.fehler_text.daten, lauf.fehler_text.größe);
        if (lauf.fehler_stelle.zeile > 0)
        {
            bis_json_schreiber_cstr(&z, "\n  bei ");
            bis_json_schreiber_roh(&z, lauf.fehler_stelle.datei.daten, lauf.fehler_stelle.datei.größe);
            ins_format(&z, ":%d:%d", lauf.fehler_stelle.zeile, lauf.fehler_stelle.spalte);
        }
        bis_json_schreiber_zeichen(&z, '\n');
        ins_ausgabe_senden(i, "stderr", bis_json_schreiber_text(&z));
        bis_json_schreiber_zerstören(&z);
    }
    ins_format(ins_ereignis_anfang(i, "exited"), "\"exitCode\":%lld",
        lauf.erfolgreich ? (long long)lauf.rückgabe_ganz : 1LL);
    ins_ereignis_ende(i);
    ins_ereignis_anfang(i, "terminated");
    ins_ereignis_ende(i);
}

int
spf_inspektor_ausführen(
    BIS_betriebssystem_t bs, const SPF_inspektor_leitung_t* leitung, const SPF_inspektor_vorgabe_t* vorgabe)
{
    INS_anschluss_t* anschluss = (INS_anschluss_t*)bis_betriebssystem_speicher_anfordern((g64)sizeof(INS_anschluss_t));
    if (anschluss == NULL)
    {
        return 1;
    }
    SPF_inspektor_t i = {
        .bs = bs,
        .anschluss = anschluss,
        .leitung = leitung,
        .vorgabe = vorgabe,
        .dauer = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0),
        .punkte = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0),
        .kurz = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0),
        .stand = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0),
    };
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    i.stand_leer = bis_speicher_marke(&i.stand);
    i.schöpfer = spf_schöpfer(&i.dauer, &flüchtig, bs);
    i.schöpfer.erweiterungen = vorgabe->erweiterungen;
    *anschluss = (INS_anschluss_t){
        .zuschauer = { .kontext = anschluss, .Betreten = ins_betreten, .Verlassen = ins_verlassen,
            .VorBefehl = ins_vor_befehl, .Fehler = ins_fehler },
        .inspektor = &i,
    };
    bis_json_schreiber_init(&i.antwort, bs);
    bis_bs_sperre_init(&anschluss->sperre);
    bis_sf_init(&i.haltepunkte);
    bis_sf_init(&i.rahmen);
    bis_sf_init(&i.verweise);

    while (!i.getrennt)
    {
        if (i.phase == INS_PHASE_BEREIT && i.startbereit && i.abbruch == 0)
        {
            ins_programm_ausführen(&i);
            continue;
        }
        ins_post(&i, true);
    }

    spf_fremd_freigeben(i.einstellungen.fremd);
    if (i.einstellungen.werkbank != NULL)
    {
        spf_werkbank_dienst_freigeben((SPF_werkbank_dienst_t*)i.einstellungen.werkbank);
    }
    if (!anschluss->zuschauer.aufgegeben)
    {
        bis_bs_sperre_zerstören(&anschluss->sperre);
        bis_betriebssystem_speicher_freigeben(anschluss);
    }
    bis_json_schreiber_zerstören(&i.antwort);
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&i.stand);
    bis_speicher_arena_zerstören(&i.kurz);
    bis_speicher_arena_zerstören(&i.punkte);
    bis_speicher_arena_zerstören(&i.dauer);
    return 0;
}

// --- stdin und stdout ---

#define INS_POST_PLÄTZE 256

// Steht in der Leitung des Programms hinter dem, was es bis zu einem Halt ausgab. Beginnt mit Bytes, die in UTF-8 nie
// vorkommen; der Mitleser verschickt sie nicht
#define INS_MARKIERUNG "\xFF\xFEsss-inspektor-halt\xFE\xFF"
#define INS_MARKIERUNG_GRÖSSE ((g64)sizeof(INS_MARKIERUNG) - 1)

#define INS_RUF_GEDULD_NS 1000000000ULL // so lange gilt Getipptes während eines Aufrufs noch als nächster Ausdruck

typedef struct INS_stdio_t
{
    BIS_betriebssystem_t bs;
    SPF_lsp_eingabe_t ein;
    FILE* aus;
    FILE* programm;
    BIS_sperre_t sperre;     // Post, Lauf und Eingabe
    BIS_bedingung_t neues;
    BIS_text_t post[INS_POST_PLÄTZE];
    g32 anfang;
    g32 anzahl;
    w32 zu;
    n64 eingegangen;         // wächst mit jeder Nachricht, beim Ende und beim Anstoßen
    BIS_text_t laufende;     // zuletzt ausgeliefert
    BIS_sperre_t aus_sperre;
    BIS_faden_t leser;
    BIS_faden_t mitleser;
    w32 mitleser_läuft;
    FILE* einwurf;           // für die Markierungen; NULL, wenn das Programm fertig ist
    n64 markierungen;        // so viele hat der Mitleser schon erreicht

    // Eingabe des Programms. Schreiben kann warten, wenn es nichts liest, deshalb tut das ein eigener Faden
    BIS_faden_t zusteller;
    FILE* eingabe;
    BIS_json_schreiber_t eingetippt; // noch nicht zugestellt
    w32 eingabe_zu;                  // das Programm soll das Ende sehen
    w32 aus_datei;
    SPF_inspektor_lauf_e lauf;
    n64 lauf_seit_ns;
} INS_stdio_t;

static void
ins_stdio_schreiben(void* kontext, BIS_text_t nachricht)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    bis_bs_sperre_sperren(&s->aus_sperre);
    fprintf(s->aus, "Content-Length: %lld\r\n\r\n", (long long)nachricht.größe);
    fwrite(nachricht.daten, 1, (size_t)nachricht.größe, s->aus);
    fflush(s->aus);
    bis_bs_sperre_entsperren(&s->aus_sperre);
}

// --- Eingabe des Programms ---

typedef enum INS_post_art_e
{
    INS_POST_SONST = 0,
    INS_POST_GETIPPT, // `evaluate` aus der Konsole
    INS_POST_ENDE,    // das Programm soll enden
} INS_post_art_e;

static INS_post_art_e
ins_stdio_art(const BIS_json_wert_t* anfrage)
{
    BIS_text_t befehl = bis_json_text_wert(bis_json_objekt_feld(anfrage, "command"));
    if (bis_text_ist_gleich(befehl, bis_text("disconnect")) || bis_text_ist_gleich(befehl, bis_text("terminate")))
    {
        return INS_POST_ENDE;
    }
    BIS_text_t kontext = bis_json_text_wert(
        bis_json_objekt_feld(bis_json_objekt_feld(anfrage, "arguments"), "context"));
    return bis_text_ist_gleich(befehl, bis_text("evaluate")) && bis_text_ist_gleich(kontext, bis_text("repl"))
        ? INS_POST_GETIPPT : INS_POST_SONST;
}

// Ist Getipptes jetzt Eingabe des Programms und kein Ausdruck? Unter `sperre`
static w32
ins_stdio_programm_hört(INS_stdio_t* s)
{
    // Ein Aufruf in einem Ausdruck ist meist sofort fertig; dauert er, wartet er wohl selbst auf Eingabe
    return s->lauf == SPF_INSPEKTOR_LÄUFT ||
        (s->lauf == SPF_INSPEKTOR_RUFT && bis_bs_zeit_ns(&s->bs) - s->lauf_seit_ns > INS_RUF_GEDULD_NS);
}

// Gibt Getipptes als Zeile an das Programm und beantwortet die Anfrage. Unter `sperre`
static void
ins_stdio_eingabe_annehmen(INS_stdio_t* s, const BIS_json_wert_t* anfrage)
{
    BIS_text_t zeile = bis_json_text_wert(
        bis_json_objekt_feld(bis_json_objekt_feld(anfrage, "arguments"), "expression"));
    if (!s->aus_datei)
    {
        bis_json_schreiber_roh(&s->eingetippt, zeile.daten, zeile.größe);
        bis_json_schreiber_zeichen(&s->eingetippt, '\n');
        bis_bs_bedingung_wecken_alle(&s->neues);
    }
    BIS_json_schreiber_t z;
    bis_json_schreiber_init(&z, s->bs);
    ins_format(&z, "{\"seq\":0,\"type\":\"response\",\"request_seq\":%lld,\"command\":\"evaluate\",",
        (long long)bis_json_ganz_wert(bis_json_objekt_feld(anfrage, "seq"), 0));
    bis_json_schreiber_cstr(&z, s->aus_datei
        ? "\"success\":false,\"message\":\"Das Programm läuft und liest seine Eingabe aus einer Datei\"}"
        : "\"success\":true,\"body\":{\"result\":\"→ Eingabe\",\"variablesReference\":0}}");
    ins_stdio_schreiben(s, bis_json_schreiber_text(&z));
    bis_json_schreiber_zerstören(&z);
}

static void
ins_stdio_lauf(void* kontext, SPF_inspektor_lauf_e lauf)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    bis_bs_sperre_sperren(&s->sperre);
    s->lauf = lauf;
    s->lauf_seit_ns = bis_bs_zeit_ns(&s->bs);
    // Was der Editor gleich nach `continue` geschickt hat, liegt schon in der Post
    if (lauf == SPF_INSPEKTOR_LÄUFT && s->anzahl > 0)
    {
        BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        g32 bleiben = 0;
        for (g32 n = 0; n < s->anzahl; ++n)
        {
            BIS_text_t nachricht = s->post[(s->anfang + n) % INS_POST_PLÄTZE];
            w32 ok = false;
            const BIS_json_wert_t* anfrage = bis_json_parsen(&speicher, nachricht, &ok);
            if (ok && ins_stdio_art(anfrage) == INS_POST_GETIPPT)
            {
                ins_stdio_eingabe_annehmen(s, anfrage);
                s->bs.Freigeben(nachricht.daten);
                continue;
            }
            s->post[(s->anfang + bleiben++) % INS_POST_PLÄTZE] = nachricht;
        }
        s->anzahl = bleiben;
        bis_bs_bedingung_wecken_alle(&s->neues);
        bis_speicher_arena_zerstören(&speicher);
    }
    bis_bs_sperre_entsperren(&s->sperre);
}

static void
ins_stdio_zusteller(void* kontext)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    BIS_json_schreiber_t dran;
    bis_json_schreiber_init(&dran, s->bs);
    bis_bs_sperre_sperren(&s->sperre);
    while (!s->eingabe_zu)
    {
        if (s->eingetippt.größe == 0)
        {
            bis_bs_bedingung_warten(&s->neues, &s->sperre);
            continue;
        }
        BIS_json_schreiber_t leer = dran;
        dran = s->eingetippt;
        s->eingetippt = leer;
        bis_bs_sperre_entsperren(&s->sperre);
        // Hat das Programm seine Eingabe geschlossen, fällt Getipptes weg
        BIS_text_t text = bis_json_schreiber_text(&dran);
        (void)bis_bs_leitung_schreiben(s->eingabe, text.daten, text.größe);
        bis_json_schreiber_leeren(&dran);
        bis_bs_sperre_sperren(&s->sperre);
    }
    bis_bs_sperre_entsperren(&s->sperre);
    fclose(s->eingabe);
    bis_json_schreiber_zerstören(&dran);
}

static w32
ins_stdio_eingabe_aus_datei(void* kontext, const char* pfad)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    w32 erg = bis_bs_eingabe_aus_datei(pfad);
    bis_bs_sperre_sperren(&s->sperre);
    s->aus_datei = erg;
    bis_bs_sperre_entsperren(&s->sperre);
    return erg;
}

// --- Post ---

// Liest neben dem Programm her, damit eine Pause auch ankommt, während es läuft
static void
ins_stdio_leser(void* kontext)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_marke_t leer = bis_speicher_marke(&speicher);
    BIS_text_t nachricht;
    while (spf_lsp_nachricht_lesen(&s->bs, &s->ein, &nachricht))
    {
        w32 ok = false;
        const BIS_json_wert_t* anfrage = bis_json_parsen(&speicher, nachricht, &ok);
        INS_post_art_e art = ok ? ins_stdio_art(anfrage) : INS_POST_SONST;
        bis_bs_sperre_sperren(&s->sperre);
        while (s->anzahl == INS_POST_PLÄTZE && !(art == INS_POST_GETIPPT && ins_stdio_programm_hört(s)))
        {
            bis_bs_bedingung_warten(&s->neues, &s->sperre);
        }
        if (art == INS_POST_GETIPPT && ins_stdio_programm_hört(s))
        {
            ins_stdio_eingabe_annehmen(s, anfrage);
            s->bs.Freigeben(nachricht.daten);
        }
        else
        {
            s->post[(s->anfang + s->anzahl) % INS_POST_PLÄTZE] = nachricht;
            s->anzahl += 1;
            s->eingegangen += 1;
            // Wartet das Programm auf Eingabe, muss es davon loskommen, um das Ende zu sehen
            s->eingabe_zu = s->eingabe_zu || art == INS_POST_ENDE;
        }
        bis_bs_bedingung_wecken_alle(&s->neues);
        bis_bs_sperre_entsperren(&s->sperre);
        bis_speicher_bis_marke_zurücksetzen(&speicher, leer);
    }
    bis_bs_sperre_sperren(&s->sperre);
    s->zu = true;
    s->eingegangen += 1;
    s->eingabe_zu = true;
    bis_bs_bedingung_wecken_alle(&s->neues);
    bis_bs_sperre_entsperren(&s->sperre);

    // Der Editor ist weg. Hängt das Programm in einem fremden Aufruf, sieht der Inspektor das nie
    bis_bs_schlafen_ms(2000);
    bis_bs_prozess_abbrechen(0);
}

static w32
ins_stdio_lesen(void* kontext, w32 warten, BIS_text_t* nachricht, w32* zu)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    if (s->laufende.daten != NULL)
    {
        s->bs.Freigeben(s->laufende.daten);
        s->laufende = (BIS_text_t){0};
    }
    bis_bs_sperre_sperren(&s->sperre);
    while (warten && s->anzahl == 0 && !s->zu)
    {
        bis_bs_bedingung_warten(&s->neues, &s->sperre);
    }
    w32 erg = s->anzahl > 0;
    if (erg)
    {
        s->laufende = s->post[s->anfang];
        s->anfang = (s->anfang + 1) % INS_POST_PLÄTZE;
        s->anzahl -= 1;
        *nachricht = s->laufende;
        bis_bs_bedingung_wecken_alle(&s->neues);
    }
    *zu = !erg && s->zu;
    bis_bs_sperre_entsperren(&s->sperre);
    return erg;
}

static n64
ins_stdio_warten(void* kontext, n64 gesehen)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    bis_bs_sperre_sperren(&s->sperre);
    while (s->eingegangen == gesehen)
    {
        bis_bs_bedingung_warten(&s->neues, &s->sperre);
    }
    n64 erg = s->eingegangen;
    bis_bs_sperre_entsperren(&s->sperre);
    return erg;
}

static void
ins_stdio_anstoßen(void* kontext)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    bis_bs_sperre_sperren(&s->sperre);
    s->eingegangen += 1;
    bis_bs_bedingung_wecken_alle(&s->neues);
    bis_bs_sperre_entsperren(&s->sperre);
}

static void
ins_stdio_aufgeben(void* kontext)
{
    (void)kontext;
    bis_bs_prozess_abbrechen(0);
}

// So viele der `größe` Bytes lassen sich verschicken, ohne das letzte Zeichen zu zerreißen
static g64
ins_ganze_zeichen(const char* daten, g64 größe)
{
    if (größe == 0)
    {
        return 0;
    }
    g64 anfang = größe - 1;
    while (anfang > 0 && größe - anfang < 4 && ((n8)daten[anfang] & 0xC0) == 0x80)
    {
        anfang -= 1;
    }
    n8 erstes = (n8)daten[anfang];
    g64 länge = erstes >= 0xF0 ? 4 : erstes >= 0xE0 ? 3 : erstes >= 0xC0 ? 2 : 1;
    return anfang + länge > größe ? anfang : größe;
}

// Wo die erste Markierung beginnt, auch eine, deren Ende noch nicht da ist; ohne `größe`
static g64
ins_markierung_suchen(const char* daten, g64 größe)
{
    for (g64 i = 0; i < größe; ++i)
    {
        g64 übrig = größe - i;
        g64 vergleichbar = übrig < INS_MARKIERUNG_GRÖSSE ? übrig : INS_MARKIERUNG_GRÖSSE;
        if (memcmp(daten + i, INS_MARKIERUNG, (size_t)vergleichbar) == 0)
        {
            return i;
        }
    }
    return größe;
}

static void
ins_stdio_ausgabe_verschicken(INS_stdio_t* s, BIS_json_schreiber_t* z, const char* daten, g64 größe)
{
    if (größe <= 0)
    {
        return;
    }
    bis_json_schreiber_leeren(z);
    bis_json_schreiber_cstr(z,
        "{\"seq\":0,\"type\":\"event\",\"event\":\"output\",\"body\":{\"category\":\"stdout\",\"output\":");
    bis_json_schreiber_str(z, (BIS_text_t){ .daten = (char*)daten, .größe = größe, .länge = 0 });
    bis_json_schreiber_cstr(z, "}}");
    ins_stdio_schreiben(s, bis_json_schreiber_text(z));
}

// Reicht weiter, was das Programm ausgibt, und meldet erreichte Markierungen. Ein angebrochenes Zeichen wartet auf den Rest
static void
ins_stdio_mitleser(void* kontext)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    char puffer[8192];
    g64 da = 0;
    BIS_json_schreiber_t z;
    bis_json_schreiber_init(&z, s->bs);
    for (;;)
    {
        g64 n = bis_bs_leitung_lesen(s->programm, puffer + da, (g64)sizeof(puffer) - da);
        if (n <= 0)
        {
            break;
        }
        da += n;
        g64 marke = ins_markierung_suchen(puffer, da);
        while (da - marke >= INS_MARKIERUNG_GRÖSSE)
        {
            // Ein angebrochenes Zeichen davor rückt an das heran, was hinter der Markierung kommt
            g64 ganz = ins_ganze_zeichen(puffer, marke);
            ins_stdio_ausgabe_verschicken(s, &z, puffer, ganz);
            g64 danach = marke + INS_MARKIERUNG_GRÖSSE;
            memmove(puffer, puffer + ganz, (size_t)(marke - ganz));
            memmove(puffer + marke - ganz, puffer + danach, (size_t)(da - danach));
            da -= ganz + INS_MARKIERUNG_GRÖSSE;

            bis_bs_sperre_sperren(&s->sperre);
            s->markierungen += 1;
            bis_bs_bedingung_wecken_alle(&s->neues);
            bis_bs_sperre_entsperren(&s->sperre);
            marke = ins_markierung_suchen(puffer, da);
        }
        g64 ganz = ins_ganze_zeichen(puffer, marke);
        ins_stdio_ausgabe_verschicken(s, &z, puffer, ganz);
        da -= ganz;
        memmove(puffer, puffer + ganz, (size_t)da);
    }
    ins_stdio_ausgabe_verschicken(s, &z, puffer, da);
    bis_json_schreiber_zerstören(&z);
}

// Der Mitleser ist ein eigener Faden: Ohne zu warten, überholte die Haltemeldung die letzte Ausgabe
static void
ins_stdio_ausgabe_abwarten(void* kontext)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    if (s->einwurf == NULL)
    {
        return;
    }
    bis_bs_sperre_sperren(&s->sperre);
    n64 vorher = s->markierungen;
    bis_bs_sperre_entsperren(&s->sperre);
    if (!bis_bs_leitung_schreiben(s->einwurf, INS_MARKIERUNG, INS_MARKIERUNG_GRÖSSE))
    {
        return;
    }
    bis_bs_sperre_sperren(&s->sperre);
    while (s->markierungen == vorher)
    {
        bis_bs_bedingung_warten(&s->neues, &s->sperre);
    }
    bis_bs_sperre_entsperren(&s->sperre);
}

static void
ins_stdio_programm_fertig(void* kontext)
{
    INS_stdio_t* s = (INS_stdio_t*)kontext;
    bis_bs_leitungen_programm_schließen();
    if (s->einwurf != NULL)
    {
        fclose(s->einwurf);
        s->einwurf = NULL;
    }
    if (s->mitleser_läuft)
    {
        bis_bs_faden_warten(&s->mitleser);
        s->mitleser_läuft = false;
    }
}

int
spf_inspektor_stdio(BIS_betriebssystem_t bs, const SPF_inspektor_vorgabe_t* vorgabe)
{
    INS_stdio_t* s = (INS_stdio_t*)bs.Anfordern((g64)sizeof(INS_stdio_t));
    if (s == NULL)
    {
        return 1;
    }
    memset(s, 0, sizeof(*s));
    s->bs = bs; // bleibt stehen: der Leser benutzt `s` bis zum Ende des Prozesses
    if (!bis_bs_hat_fäden() || !bis_bs_leitungen_trennen(&s->ein.leitung, &s->aus, &s->programm, &s->eingabe, &s->einwurf))
    {
        fprintf(stderr, "Fehler: Der Inspektor braucht Fäden und Leitungen; auf dieser Plattform gibt es sie nicht.\n");
        return 1;
    }
    bis_bs_sperre_init(&s->sperre);
    bis_bs_sperre_init(&s->aus_sperre);
    bis_bs_bedingung_init(&s->neues);
    bis_json_schreiber_init(&s->eingetippt, bs);
    s->mitleser_läuft = bis_bs_faden_starten(&s->mitleser, ins_stdio_mitleser, s);
    if (!s->mitleser_läuft || !bis_bs_faden_starten(&s->zusteller, ins_stdio_zusteller, s) ||
        !bis_bs_faden_starten(&s->leser, ins_stdio_leser, s))
    {
        return 1;
    }
    SPF_inspektor_leitung_t leitung = {
        .kontext = s,
        .Lesen = ins_stdio_lesen,
        .Schreiben = ins_stdio_schreiben,
        .ProgrammFertig = ins_stdio_programm_fertig,
        .AusgabeAbwarten = ins_stdio_ausgabe_abwarten,
        .Lauf = ins_stdio_lauf,
        .EingabeAusDatei = ins_stdio_eingabe_aus_datei,
        .Warten = ins_stdio_warten,
        .Anstoßen = ins_stdio_anstoßen,
        .Aufgeben = ins_stdio_aufgeben,
        .programm_ausgabe = stdout,
    };
    int erg = spf_inspektor_ausführen(bs, &leitung, vorgabe);
    ins_stdio_programm_fertig(s);
    // Der Leser wartet noch auf den Editor
    bis_bs_prozess_abbrechen(erg);
    return erg;
}
