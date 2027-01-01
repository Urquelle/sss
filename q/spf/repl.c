#include "spf/repl.h"

#include "dst/eingabe.h"
#include "spf/comptime.h"
#include "spf/datentypen.h"
#include "spf/diagnostik.h"
#include "spf/erweiterung.h"
#include "spf/ir.h"
#include "spf/lexer.h"
#include "spf/modul.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/schlüsselwörter.h"
#include "spf/syntax.h"
#include "spf/verzeichnis.h"
#include "spf/vm.h"
#include "spf/zone.h"

#include <ctype.h>
#include <stdio.h>
#include <string.h>

#include "spf/repl_vorspann.c"

static void
repl_text_ausgeben(BIS_speicher_t* speicher, FILE* ausgabe, SPF_ausgabe_puffer_t* puffer, const char* text)
{
    size_t len = strlen(text);
    if (ausgabe != NULL && len > 0)
    {
        fwrite(text, 1, len, ausgabe);
    }
    if (puffer != NULL && speicher != NULL)
    {
        for (size_t i = 0; i < len; ++i)
        {
            bis_sf_hinzufügen(speicher, puffer, text[i]);
        }
    }
}

static BIS_text_t
repl_trimmen(BIS_text_t text)
{
    if (text.daten == NULL || text.größe <= 0)
    {
        return bis_text("");
    }

    g64 start = 0;
    g64 ende = text.größe;
    while (start < ende && isspace((unsigned char)text.daten[start]))
    {
        start += 1;
    }
    while (ende > start && isspace((unsigned char)text.daten[ende - 1]))
    {
        ende -= 1;
    }

    BIS_text_t erg = {
        .daten = text.daten + start,
        .größe = ende - start,
        .länge = ende - start,
    };
    return erg;
}

// Was die REPL über eine Eingabe wissen muss, aus der Gliederfolge gelesen.
// Texte und Kommentare zählen so nicht mit.
typedef struct repl_befund_t
{
    w32 leer;        // nur Leerraum und Kommentare
    w32 offen;       // offene Klammer, offener Text oder Blockkommentar
    w32 rumpf_fehlt; // Deklarationskopf, dem der Rumpf '{ ... }' noch fehlt
    w32 definition;  // '||' außerhalb aller Klammern
    w32 balken;      // '|' außerhalb aller Klammern (darin ist es ein Lambda), '|>' oder '<|'
    w32 zuweisung;   // '=', '+=', ... außerhalb aller Klammern
    g32 erstes;
    g32 zweites;
    g32 letztes;
} repl_befund_t;

// `laden` unwahr: `#erweiterung` in der Eingabe lädt nichts, sie ist noch nicht abgeschickt
static BIS_Feld(SPF_glied_t*)
repl_glieder(SPF_repl_t* repl, BIS_speicher_t* speicher, BIS_text_t eingabe, w32 laden, SPF_lexer_t** lexer)
{
    SPF_schöpfer_t* schöpfer = (SPF_schöpfer_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_schöpfer_t));
    *schöpfer = spf_schöpfer(speicher, speicher, repl->bs);
    schöpfer->erweiterungen = laden ? repl->erweiterungen : NULL;
    *lexer = spf_lexer(speicher, bis_text("<repl>"), eingabe);
    for (n64 i = 0; i < bis_sf_anzahl(&repl->eingeschaltet); ++i)
    {
        spf_erweiterung_einschalten(schöpfer, *lexer, bis_sf_wert(&repl->eingeschaltet, i));
    }
    return spf_lexer_starten(schöpfer, *lexer, 0);
}

static repl_befund_t
repl_untersuchen(SPF_repl_t* repl, BIS_speicher_t* speicher, BIS_text_t eingabe)
{
    repl_befund_t erg = {0};

    BIS_speicher_marke_t marke = bis_speicher_marke(speicher);
    SPF_lexer_t* lexer = NULL;
    BIS_Feld(SPF_glied_t*) glieder = repl_glieder(repl, speicher, eingabe, true, &lexer);

    g32 anzahl = bis_feld_anzahl(glieder) - 1; // das letzte Glied ist das Dateiende
    g32 tiefe = 0;
    w32 geschweift = false;
    w32 pfeil = false;
    w32 rumpf_wort = false;
    g32 vorher = SPF_GLIED_ENDE;

    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_glied_t* glied = bis_feld_zgr_element(glieder, i);
        switch (glied->art)
        {
            case SPF_GLIED_GKLAMMER_AUF:
                geschweift = true;
                tiefe += 1;
                break;
            case SPF_GLIED_RKLAMMER_AUF:
            case SPF_GLIED_EKLAMMER_AUF:
                tiefe += 1;
                break;
            case SPF_GLIED_GKLAMMER_ZU:
            case SPF_GLIED_RKLAMMER_ZU:
            case SPF_GLIED_EKLAMMER_ZU:
                tiefe -= 1;
                break;
            case SPF_GLIED_BALKEN:
                erg.balken = erg.balken || tiefe == 0;
                if (tiefe == 0 && vorher == SPF_GLIED_BALKEN &&
                    ((SPF_glied_t*)bis_feld_zgr_element(glieder, i + 1))->art != SPF_GLIED_ZUWEISUNG) // nicht `||=`
                {
                    erg.definition = true;
                }
                break;
            case SPF_GLIED_DREIECK_RECHTS:
            case SPF_GLIED_DREIECK_LINKS:
                erg.balken = true;
                break;
            case SPF_GLIED_ZUWEISUNG:
            case SPF_GLIED_ZUWEISUNG_PLUS:
            case SPF_GLIED_ZUWEISUNG_MINUS:
            case SPF_GLIED_ZUWEISUNG_STERN:
            case SPF_GLIED_ZUWEISUNG_PISA:
            case SPF_GLIED_ZUWEISUNG_PROZENT:
            case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT:
                if (tiefe == 0)
                {
                    erg.zuweisung = true;
                }
                break;
            case SPF_GLIED_PFEIL:
                pfeil = true;
                break;
            case SPF_GLIED_BEZEICHNER:
                if (bis_text_ist_gleich(glied->text, bis_text("schablone")) ||
                    bis_text_ist_gleich(glied->text, bis_text("variante")) ||
                    bis_text_ist_gleich(glied->text, bis_text("vertrag")) ||
                    (i == 0 && bis_text_ist_gleich(glied->text, bis_text("impl"))))
                {
                    rumpf_wort = true;
                }
                break;
            default:
                break;
        }
        if (i == 0)
        {
            erg.erstes = glied->art;
        }
        if (i == 1)
        {
            erg.zweites = glied->art;
        }
        erg.letztes = glied->art;
        vorher = glied->art;
    }

    erg.leer = anzahl <= 0;
    erg.offen = tiefe > 0;
    // Diese Kennung meldet der Lexer nur für offene Texte und Blockkommentare
    for (g32 i = 0; i < bis_feld_anzahl(lexer->diagnostik.meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(lexer->diagnostik.meldungen, i);
        if (m->fehler->kennung == SPF_FEHLER_KENNUNG_GLIED_ERWARTET)
        {
            erg.offen = true;
        }
    }

    w32 kopf = erg.definition
        ? (pfeil || rumpf_wort || erg.letztes == SPF_GLIED_RKLAMMER_ZU)
        : rumpf_wort && erg.erstes == SPF_GLIED_BEZEICHNER;
    erg.rumpf_fehlt = kopf && !geschweift && erg.letztes != SPF_GLIED_PUNKT;

    bis_speicher_bis_marke_zurücksetzen(speicher, marke);
    return erg;
}

// Deklarationen, Zuweisungen, Blöcke und '#'-Anweisungen sind keine Ausdrücke; '#!' ist einer
static w32
repl_ist_ausdruck(repl_befund_t befund)
{
    return !befund.balken && !befund.zuweisung &&
        befund.letztes != SPF_GLIED_PUNKT && befund.letztes != SPF_GLIED_GKLAMMER_ZU &&
        (befund.erstes != SPF_GLIED_RAUTE || befund.zweites == SPF_GLIED_AUSRUFEZEICHEN);
}

// Bei Deklarationen und Anweisungen darf der Schlusspunkt fehlen; Parser und Verlauf brauchen ihn.
// Er kommt auf eine eigene Zeile, damit ihn kein Kommentar verschluckt.
static BIS_text_t
repl_mit_schlusspunkt(BIS_speicher_t* speicher, BIS_text_t eingabe, repl_befund_t befund)
{
    // Nach '}' endet eine Deklaration von selbst, eine Zuweisung wie 'p = P { ... }' nicht
    if (befund.leer || befund.letztes == SPF_GLIED_PUNKT ||
        (befund.letztes == SPF_GLIED_GKLAMMER_ZU && (befund.definition || !befund.zuweisung)))
    {
        return eingabe;
    }

    char* buf = (char*)speicher->Anfordern(speicher, eingabe.größe + 3);
    memcpy(buf, eingabe.daten, (size_t)eingabe.größe);
    memcpy(buf + eingabe.größe, "\n.", 3);
    return bis_text(buf);
}

static char*
repl_quelltext_bauen(
    BIS_speicher_t* speicher,
    SPF_repl_t* repl,
    BIS_text_t zusatz_oben,
    BIS_text_t ausführen_rumpf)
{
    n64 verlauf_len = bis_sf_anzahl(&repl->verlauf);
    const char* rahmen_start = "\nAusführen || () {\n";
    const char* rahmen_ende  = "\n}\n";

    g64 gesamt = (g64)verlauf_len + zusatz_oben.größe + 1 +
                 (g64)strlen(rahmen_start) + ausführen_rumpf.größe + (g64)strlen(rahmen_ende) + 1;
    char* buf = (char*)speicher->Anfordern(speicher, gesamt);
    g64 pos = 0;

    for (n64 i = 0; i < verlauf_len; ++i)
    {
        buf[pos++] = bis_sf_wert(&repl->verlauf, i);
    }
    if (zusatz_oben.größe > 0)
    {
        // Genau dort steht sie auch, wenn sie im Verlauf ist: an der Stelle erkennt die Sitzung sie wieder
        memcpy(buf + pos, zusatz_oben.daten, (size_t)zusatz_oben.größe);
        pos += zusatz_oben.größe;
        buf[pos++] = '\n';
    }

    size_t rs_len = strlen(rahmen_start);
    memcpy(buf + pos, rahmen_start, rs_len);
    pos += (g64)rs_len;

    if (ausführen_rumpf.größe > 0)
    {
        memcpy(buf + pos, ausführen_rumpf.daten, (size_t)ausführen_rumpf.größe);
        pos += ausführen_rumpf.größe;
    }

    size_t re_len = strlen(rahmen_ende);
    memcpy(buf + pos, rahmen_ende, re_len);
    pos += (g64)re_len;
    buf[pos] = '\0';
    return buf;
}

// Wo ein Stück der Eingabe im gebauten Quelltext steht
typedef struct repl_stück_t
{
    g64 eingabe_von;
    g64 größe;
    g64 quelle_von;
} repl_stück_t;

// Ein Ausdruck wird ausgewertet und ausgegeben: #ausgabe (<eingabe>)
// Die Klammer steht auf eigener Zeile, damit sie kein Kommentar verschluckt
static char*
repl_quelltext_ausdruck(SPF_repl_t* repl, BIS_text_t oben, BIS_text_t ausdruck, repl_stück_t* stück)
{
    static const char anfang[] = "#ausgabe (";
    const g64 n = (g64)sizeof(anfang) - 1;
    char* rumpf = (char*)repl->fspeicher->Anfordern(repl->fspeicher, n + ausdruck.größe + 3);
    memcpy(rumpf, anfang, (size_t)n);
    memcpy(rumpf + n, ausdruck.daten, (size_t)ausdruck.größe);
    memcpy(rumpf + n + ausdruck.größe, "\n)", 3);
    char* erg = repl_quelltext_bauen(repl->fspeicher, repl, oben, bis_text(rumpf));
    // Dahinter stehen nur noch »\n)« und das Ende des Rahmens »\n}\n«
    *stück = (repl_stück_t){ .größe = ausdruck.größe, .quelle_von = (g64)strlen(erg) - 5 - ausdruck.größe };
    return erg;
}

static void
repl_verlauf_anhängen(SPF_repl_t* repl, BIS_text_t zeile)
{
    for (g64 i = 0; i < zeile.größe; ++i)
    {
        bis_sf_hinzufügen(repl->pspeicher, &repl->verlauf, zeile.daten[i]);
    }
    bis_sf_hinzufügen(repl->pspeicher, &repl->verlauf, '\n');
}

// Muss die Eingabe im Verlauf stehen, damit spätere sie sehen? Reine Anweisungen haben gewirkt, das genügt
static w32
repl_deklariert(const SYN_asb_t* asb, BIS_text_t quelle, g32 ab)
{
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        const SYN_knoten_t* k = bis_feld_zgr_element(asb->anweisungen, i);
        if (k == NULL || (bis_text_ist_gleich(spf_stelle_datei(&k->spanne.von), quelle) && k->spanne.von.versatz < ab))
        {
            continue;
        }
        switch (k->art)
        {
            case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
            case AST_KNOTEN_ANWEISUNG_WENN:
            case AST_KNOTEN_ANWEISUNG_FÜR:
            case AST_KNOTEN_ANWEISUNG_SOLANGE:
            case AST_KNOTEN_ANWEISUNG_WEICHE:
            case AST_KNOTEN_ANWEISUNG_BLOCK:
            case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
            case AST_KNOTEN_ANWEISUNG_AUSGABE:
            case AST_KNOTEN_ANWEISUNG_ANNAHME: break;
            case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
                if (k->anweisung->mehrfach_bindung.ist_global)
                {
                    return true;
                }
                break;
            default: return true;
        }
    }
    return false;
}

static void
repl_prägung_setzen(BIS_speicher_t* speicher, BIS_tabelle_t* tabelle, BIS_text_t datei, n64 prägung)
{
    n64* wert = (n64*)bis_tabelle_suchen(tabelle, datei);
    if (wert == NULL)
    {
        wert = (n64*)speicher->Anfordern(speicher, (g64)sizeof(n64));
        char* name = (char*)speicher->Anfordern(speicher, datei.größe + 1);
        memcpy(name, datei.daten, (size_t)datei.größe);
        name[datei.größe] = '\0';
        bis_tabelle_setzen(speicher, tabelle, bis_text(name), wert);
    }
    *wert = prägung;
}

// Hält fest, was nach dieser Eingabe steht, damit die nächste es nicht noch einmal ausführt
static void
repl_fortsetzung_nachführen(SPF_repl_t* repl, const SPF_schöpfer_t* schöpfer, const SEM_t* sem)
{
    BIS_speicher_t* speicher = spf_vm_sitzung_speicher(repl->sitzung);
    SPF_fortsetzung_t* f = &repl->fortsetzung;
    f->bis = (g32)bis_sf_anzahl(&repl->verlauf);

    for (n64 i = 0; i < bis_sf_anzahl(&schöpfer->module->module); ++i)
    {
        const SPF_modul_t* m = bis_sf_element(&schöpfer->module->module, i);
        if (m->status == SPF_MODUL_STATUS_GELADEN)
        {
            repl_prägung_setzen(speicher, f->module, m->schlüssel, m->prägung);
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(sem->asb->anweisungen); ++i)
    {
        const SYN_knoten_t* k = bis_feld_zgr_element(sem->asb->anweisungen, i);
        const SPF_stelle_t* stelle = &k->spanne.von;
        if (spf_stelle_datei(stelle).größe > 0 && !bis_text_ist_gleich(spf_stelle_datei(stelle), f->quelle) &&
            !spf_schöpfer_schon_gelaufen(schöpfer, NULL, stelle))
        {
            repl_prägung_setzen(
                speicher, f->geladene, spf_stelle_datei(stelle), spf_fortsetzung_prägung(spf_stelle_text(stelle)));
        }
    }

    const SEM_umgebung_plan_t* plan = sem->umgebung_plan;
    for (n64 i = 0; i < bis_sf_anzahl(&plan->felder); ++i)
    {
        const SEM_umgebung_feld_t* feld = bis_sf_element(&plan->felder, i);
        f->speicherwirt_steht = f->speicherwirt_steht || feld->eingebaut;
        w32 bekannt = false;
        for (n64 k = 0; k < bis_sf_anzahl(&f->umgebung) && !bekannt; ++k)
        {
            SPF_fortsetzung_platz_t* alt = bis_sf_element(&f->umgebung, k);
            bekannt = bis_text_ist_gleich(alt->name, feld->name);
            if (bekannt && alt->versatz != feld->versatz)
            {
                alt->versatz = feld->versatz;
                alt->größe = feld->datentyp->größe;
            }
        }
        if (!bekannt)
        {
            char* name = (char*)speicher->Anfordern(speicher, feld->name.größe + 1);
            memcpy(name, feld->name.daten, (size_t)feld->name.größe);
            name[feld->name.größe] = '\0';
            SPF_fortsetzung_platz_t platz = { .name = bis_text(name), .versatz = feld->versatz,
                .größe = feld->datentyp->größe };
            bis_sf_hinzufügen(speicher, &f->umgebung, platz);
        }
    }
}

static void
repl_sitzung_beginnen(SPF_repl_t* repl)
{
    if (repl->sitzung != NULL)
    {
        return;
    }
    repl->sitzung = spf_vm_sitzung_erstellen();
    BIS_speicher_t* speicher = spf_vm_sitzung_speicher(repl->sitzung);
    memset(&repl->fortsetzung, 0, sizeof(repl->fortsetzung));
    repl->fortsetzung.quelle = bis_text("<repl>");
    repl->fortsetzung.module = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, repl->fortsetzung.module, 32);
    repl->fortsetzung.geladene = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, repl->fortsetzung.geladene, 8);
    bis_sf_init(&repl->fortsetzung.umgebung);
    repl->gedächtnis.speicher = speicher;
    repl->gedächtnis.sitzung = repl->sitzung;
    bis_sf_init(&repl->gedächtnis.ergebnisse);
}

void
spf_repl_freigeben(SPF_repl_t* repl)
{
    bis_sf_leeren(&repl->verlauf);
    bis_sf_leeren(&repl->eingeschaltet);
    spf_vm_sitzung_freigeben(repl->sitzung);
    repl->sitzung = NULL;
    repl_vorspann_freigeben(repl);
    repl->vorspann_zu_groß = false;
}

SPF_repl_t*
spf_repl_erstellen(BIS_speicher_t* pspeicher)
{
    if (pspeicher == NULL)
    {
        return NULL;
    }

    SPF_repl_t* erg = (SPF_repl_t*)pspeicher->Anfordern(pspeicher, (g64)sizeof(SPF_repl_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_repl_t));
    }
    return erg;
}

void
spf_repl_init(
    BIS_speicher_t* pspeicher,
    BIS_speicher_t* fspeicher,
    BIS_betriebssystem_t bs,
    SPF_repl_t* repl)
{
    if (repl == NULL)
    {
        return;
    }

    memset(repl, 0, sizeof(SPF_repl_t));
    repl->pspeicher = pspeicher;
    repl->fspeicher = fspeicher;
    repl->bs = bs;
    bis_sf_init(&repl->verlauf);
    bis_sf_init(&repl->eingeschaltet);
    bis_sf_init(&repl->offen);
    repl->zeige_ir = false;
    repl->beenden = false;
    repl->max_schritte = 1000000ULL;
#if defined(_WIN32) || defined(WIN32)
    repl->ziel_sysv = false;
#else
    repl->ziel_sysv = true;
#endif
#if defined(__wasm__)
    repl->ziel_web = true;
#else
    repl->ziel_web = false;
#endif
}

// Die Eingabe kommt nicht in den Verlauf: ihre Namen sind wieder frei, und ihre `#!` laufen beim nächsten Mal wieder
static void
repl_eingabe_verwerfen(SPF_repl_t* repl, n64 ab)
{
    spf_vm_sitzung_abschließen(repl->sitzung, false);
    while (bis_sf_anzahl(&repl->gedächtnis.ergebnisse) > ab)
    {
        bis_sf_entfernen_ende(&repl->gedächtnis.ergebnisse);
    }
    repl_vorspann_nach_verwerfen(repl);
}

// Übersetzt und führt eine vollständige, getrimmte Eingabe aus.
static SPF_repl_ergebnis_t
repl_eingabe_ausführen(
    SPF_repl_t* repl,
    BIS_text_t getrimmt,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer)
{
    SPF_repl_ergebnis_t erg = {0};
    repl_befund_t befund = repl_untersuchen(repl, repl->fspeicher, getrimmt);
    if (befund.leer && !befund.offen)
    {
        erg.erfolgreich = true;
        return erg;
    }

    // Fluechtige Arena mit Checkpoint schuetzen (0 Memory-Leaks im Dauerbetrieb!)
    BIS_speicher_marke_t marke = bis_speicher_marke(repl->fspeicher);
    repl_sitzung_beginnen(repl);
    n64 gemerkt_vorher = bis_sf_anzahl(&repl->gedächtnis.ergebnisse);

    w32 ist_ausgabe_anweisung = (getrimmt.größe >= 8 && strncmp(getrimmt.daten, "#ausgabe", 8) == 0);
    w32 in_verlauf_speichern = false;

    char* quelltext = NULL;
    if (repl_ist_ausdruck(befund))
    {
        repl_stück_t stück;
        quelltext = repl_quelltext_ausdruck(repl, bis_text(""), getrimmt, &stück);
    }
    else if (ist_ausgabe_anweisung)
    {
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, bis_text(""), getrimmt);
    }
    else
    {
        // Pruefe ob Eingabe selbst eine Deklaration/Routine/Typ ist -> auf Top-Level
        getrimmt = repl_mit_schlusspunkt(repl->fspeicher, getrimmt, befund);
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, getrimmt, bis_text(""));
        in_verlauf_speichern = true;
    }

    BIS_text_t quelle = bis_text("<repl>");
    SPF_schöpfer_t eigener = repl_schöpfer(repl, repl->fspeicher);
    repl_programm_t programm = repl_programm_beginnen(repl, &eigener, bis_text(quelltext));
    BIS_speicher_t* sp = programm.speicher;
    SPF_schöpfer_t* schöpfer = programm.schöpfer;
    SYN_asb_t* asb = programm.asb;

    SPF_diagnostik_t* gesamt_diag = spf_diagnostik(sp);
    spf_diagnostik_übernehmen(sp, gesamt_diag, &programm.lexer->diagnostik);
    spf_diagnostik_übernehmen(sp, gesamt_diag, &programm.syntax->diagnostik);
    if (programm.vorspann_neu)
    {
        spf_diagnostik_übernehmen(sp, gesamt_diag, programm.vorspann->semantik->diagnostik); // Warnungen der Module
    }

    SEM_t* sem = NULL;
    if (!spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
    {
        sem = repl_semantik_neu(&programm);
        sem_starten(schöpfer, sem, true);
        spf_erweiterungen_ausführen(schöpfer, sem);
        spf_diagnostik_übernehmen(sp, gesamt_diag, sem->diagnostik);
    }

    SPF_ausgabe_puffer_t lokaler_puffer = {0};
    bis_sf_init(&lokaler_puffer);

    if (!spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
    {
        // Ein Feld aus einer verworfenen Eingabe hinterlässt seinen Wert, sein Platz wird darum nicht wieder vergeben
        if (sem->umgebung_plan->größe > repl->fortsetzung.umgebung_größe)
        {
            repl->fortsetzung.umgebung_größe = sem->umgebung_plan->größe;
        }
        SPF_comptime_optionen_t ct_opt = {
            .max_schritte = SPF_COMPTIME_STANDARD_FUEL,
            .ausgabe = ausgabe,
            .ausgabe_puffer = ausgabe_puffer != NULL ? &lokaler_puffer : NULL,
            .fremd = repl->fremd,
            .gedächtnis = &repl->gedächtnis,
        };
        // Nur die neuen Meldungen übernehmen: die Warnungen der Semantik sind schon da
        g32 vorher = bis_feld_anzahl(sem->diagnostik->meldungen);
        spf_comptime_ausführen(sp, schöpfer, asb, sem, ct_opt);
        for (g32 i = vorher; i < bis_feld_anzahl(sem->diagnostik->meldungen); ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, i);
            spf_diagnostik_melden(sp, gesamt_diag, m);
        }
    }

    // Warnungen allein halten die Eingabe nicht auf
    if (spf_diagnostik_hat_meldungen(*gesamt_diag) && !spf_diagnostik_hat_abbruchgrund(*gesamt_diag) && ausgabe != NULL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(gesamt_diag->meldungen); ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(gesamt_diag->meldungen, i);
            // Warnungen zu früheren Zeilen standen dort schon
            if (!bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), quelle) ||
                !spf_schöpfer_schon_gelaufen(schöpfer, NULL, &m->spanne.von))
            {
                spf_diagnostik_meldung_ausgeben(*m, ausgabe);
            }
        }
    }

    if (spf_diagnostik_hat_abbruchgrund(*gesamt_diag))
    {
        g32 anz = bis_feld_anzahl(gesamt_diag->meldungen);
        erg.fehler_anzahl = anz;
        erg.erfolgreich = false;
        if (ausgabe != NULL)
        {
            for (g32 i = 0; i < anz; ++i)
            {
                SPF_meldung_t* m = bis_feld_zgr_element(gesamt_diag->meldungen, i);
                spf_diagnostik_meldung_ausgeben(*m, ausgabe);
            }
        }
        repl_eingabe_verwerfen(repl, gemerkt_vorher);
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, schöpfer, asb, sem);
    g32 meldungen_vorher = bis_feld_anzahl(sem->diagnostik->meldungen);
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    if (modul != NULL)
    {
        spf_senker_code_prüfen(senker, modul->haupt_routine_id);
    }
    if (spf_diagnostik_hat_fehler(*sem->diagnostik))
    {
        erg.erfolgreich = false;
        erg.fehler_anzahl = bis_feld_anzahl(sem->diagnostik->meldungen) - meldungen_vorher;
        for (g32 i = meldungen_vorher; i < bis_feld_anzahl(sem->diagnostik->meldungen) && ausgabe != NULL; ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, i);
            spf_diagnostik_meldung_ausgeben(*m, ausgabe);
        }
        repl_eingabe_verwerfen(repl, gemerkt_vorher);
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    if (repl->zeige_ir && ausgabe != NULL)
    {
        fprintf(ausgabe, "\n--- IR ---\n");
        spf_ir_modul_ausgeben(modul, ausgabe);
    }

    void* artefakt = spf_vm_übersetzen(sp, modul, gesamt_diag);
    if (artefakt == NULL)
    {
        erg.erfolgreich = false;
        erg.fehler_anzahl = bis_feld_anzahl(gesamt_diag->meldungen);
        repl_eingabe_verwerfen(repl, gemerkt_vorher);
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    SPF_backend_optionen_t vm_opt = {
        .max_schritte = repl->max_schritte > 0 ? repl->max_schritte : 1000000ULL,
        .speicher_größe = 0,
        .ausgabe = ausgabe,
        .ausgabe_puffer = ausgabe_puffer != NULL ? &lokaler_puffer : NULL,
        .fremd = repl->fremd,
    };
    SPF_backend_ergebnis_t vm_erg =
        spf_vm_sitzung_ausführen(sp, repl->sitzung, artefakt, modul->haupt_routine_id, vm_opt);

    if (ausgabe_puffer != NULL)
    {
        n64 p_anz = bis_sf_anzahl(&lokaler_puffer);
        for (n64 i = 0; i < p_anz; ++i)
        {
            bis_sf_hinzufügen(repl->pspeicher, ausgabe_puffer, bis_sf_wert(&lokaler_puffer, i));
        }
    }

    if (!vm_erg.erfolgreich)
    {
        erg.erfolgreich = false;
        erg.fehler_anzahl = 1;
        char fbuf[256];
        snprintf(fbuf, sizeof(fbuf), "Laufzeitfehler: %.*s\n",
            (int)vm_erg.fehler_text.größe, vm_erg.fehler_text.daten != NULL ? vm_erg.fehler_text.daten : "");
        repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer, fbuf);
        repl_eingabe_verwerfen(repl, gemerkt_vorher);
        bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
        return erg;
    }

    // Nur bei fehlerfreier Ausfuehrung in den dauerhaften Verlauf uebernehmen!
    n64 eingeschaltet = bis_sf_anzahl(&repl->eingeschaltet);
    w32 schaltet_ein = bis_sf_anzahl(&programm.lexer->aktive) > eingeschaltet;
    if (in_verlauf_speichern && (schaltet_ein || repl_deklariert(asb, quelle, repl->fortsetzung.bis)))
    {
        for (n64 i = eingeschaltet; i < bis_sf_anzahl(&programm.lexer->aktive); ++i)
        {
            // Der Name gehört der geladenen Erweiterung und bleibt so lange wie sie
            bis_sf_hinzufügen(repl->pspeicher, &repl->eingeschaltet,
                bis_sf_wert(&programm.lexer->aktive, i)->erweiterung->name);
        }
        spf_vm_sitzung_abschließen(repl->sitzung, true);
        repl_verlauf_anhängen(repl, getrimmt);
        repl_fortsetzung_nachführen(repl, schöpfer, sem);
    }
    else
    {
        repl_eingabe_verwerfen(repl, gemerkt_vorher);
    }

    bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
    erg.erfolgreich = true;
    return erg;
}

static void
repl_offene_verwerfen(SPF_repl_t* repl)
{
    bis_sf_leeren(&repl->offen);
    repl->wartet_auf_rumpf = false;
}

static BIS_text_t
repl_offene_kopieren(SPF_repl_t* repl)
{
    n64 anzahl = bis_sf_anzahl(&repl->offen);
    char* buf = (char*)repl->fspeicher->Anfordern(repl->fspeicher, (g64)anzahl + 1);
    for (n64 i = 0; i < anzahl; ++i)
    {
        buf[i] = bis_sf_wert(&repl->offen, i);
    }
    buf[anzahl] = '\0';
    return bis_text(buf);
}

SPF_repl_ergebnis_t
spf_repl_abschließen(
    SPF_repl_t* repl,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer)
{
    SPF_repl_ergebnis_t erg = {0};
    if (repl == NULL || repl->fspeicher == NULL)
    {
        return erg;
    }
    if (bis_sf_anzahl(&repl->offen) == 0)
    {
        erg.erfolgreich = true;
        return erg;
    }

    BIS_speicher_marke_t marke = bis_speicher_marke(repl->fspeicher);
    BIS_text_t eingabe = repl_offene_kopieren(repl);
    repl_offene_verwerfen(repl);
    erg = repl_eingabe_ausführen(repl, repl_trimmen(eingabe), ausgabe, ausgabe_puffer);
    bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
    return erg;
}

static w32
repl_ist_befehl(BIS_text_t text)
{
    static const char* befehle[] = {
        ":ende", ":q", ":beenden", ":leeren", ":ir", ":hilfe", ":abbrechen",
    };
    for (size_t i = 0; i < sizeof(befehle) / sizeof(befehle[0]); ++i)
    {
        if (bis_text_ist_gleich(text, bis_text((char*)befehle[i])))
        {
            return true;
        }
    }
    return false;
}

SPF_repl_ergebnis_t
spf_repl_zeile_ausführen(
    SPF_repl_t* repl,
    BIS_text_t zeile,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer)
{
    SPF_repl_ergebnis_t erg = {0};
    if (repl == NULL || repl->fspeicher == NULL)
    {
        return erg;
    }

    BIS_text_t getrimmt = repl_trimmen(zeile);
    w32 ist_offen = bis_sf_anzahl(&repl->offen) > 0;
    if (getrimmt.größe == 0 && !ist_offen)
    {
        erg.erfolgreich = true;
        return erg;
    }

    // REPL-Kommandos beginnen mit ':'. In einer Fortsetzung gelten nur die bekannten
    // (':' ist auch die Division) und sie verwerfen die offene Eingabe.
    if (getrimmt.größe > 0 && getrimmt.daten[0] == ':' && (!ist_offen || repl_ist_befehl(getrimmt)))
    {
        repl_offene_verwerfen(repl);
        erg.ist_befehl = true;
        erg.erfolgreich = true;

        if (bis_text_ist_gleich(getrimmt, bis_text(":ende")) ||
            bis_text_ist_gleich(getrimmt, bis_text(":q")) ||
            bis_text_ist_gleich(getrimmt, bis_text(":beenden")))
        {
            repl->beenden = true;
            erg.beenden = true;
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":abbrechen")))
        {
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":leeren")))
        {
            spf_repl_freigeben(repl);
            repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer, "REPL-Verlauf geleert.\n");
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":ir")))
        {
            repl->zeige_ir = !repl->zeige_ir;
            repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer,
                repl->zeige_ir ? "IR-Ausgabe aktiviert.\n" : "IR-Ausgabe deaktiviert.\n");
            return erg;
        }
        if (bis_text_ist_gleich(getrimmt, bis_text(":hilfe")))
        {
            repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer,
                "SSS REPL-Befehle:\n"
                "  :hilfe   - Diese Hilfe anzeigen\n"
                "  :leeren  - Variablen, Routinen und Speicher zurücksetzen\n"
                "  :ir      - SSA-IR Ausgabe ein-/ausschalten\n"
                "  :abbrechen - offene mehrzeilige Eingabe verwerfen\n"
                "  :ende    - REPL beenden (auch :q)\n"
                "Tasten im Terminal:\n"
                "  Eingabe  - ausführen, wenn die Eingabe vollständig ist und der Cursor an ihrem Ende steht, sonst neue Zeile\n"
                "  Alt+Eingabe, Strg+J - immer eine neue Zeile\n"
                "  Hoch, Runter - Zeile wechseln, am Rand durch den Verlauf; Bild hoch und Bild runter immer\n"
                "  Strg+R   - im Verlauf suchen, noch einmal: weiter zurück\n"
                "  Strg+Z, Alt+Z - rückgängig, wiederholen\n"
                "  Strg+K, Strg+U, Strg+W, Strg+Y - bis Zeilenende, bis Zeilenanfang, Wort löschen; Gelöschtes einfügen\n"
                "  Strg+L   - Bildschirm leeren\n"
                "  Strg+C   - Eingabe verwerfen\n"
                "  Strg+D   - beenden, wenn die Eingabe leer ist\n");
            return erg;
        }

        repl_text_ausgeben(repl->pspeicher, ausgabe, ausgabe_puffer,
            "Unbekannter Befehl. Tippe :hilfe für eine Übersicht.\n");
        erg.erfolgreich = false;
        return erg;
    }

    w32 vorher_erfolgreich = true;
    g32 vorher_fehler = 0;
    if (repl->wartet_auf_rumpf)
    {
        // Eine Leerzeile oder eine Zeile, die nicht mit '{' beginnt, beendet den Kopf ohne Rumpf
        repl_befund_t neu = repl_untersuchen(repl, repl->fspeicher, getrimmt);
        if (getrimmt.größe == 0 || (!neu.leer && neu.erstes != SPF_GLIED_GKLAMMER_AUF))
        {
            erg = spf_repl_abschließen(repl, ausgabe, ausgabe_puffer);
            if (getrimmt.größe == 0)
            {
                return erg;
            }
            vorher_erfolgreich = erg.erfolgreich;
            vorher_fehler = erg.fehler_anzahl;
            ist_offen = false;
        }
    }

    // Folgezeilen behalten ihre Einrückung, sie kann Teil eines Textes sein
    BIS_text_t teil = ist_offen ? zeile : getrimmt;
    while (teil.größe > 0 && (teil.daten[teil.größe - 1] == '\n' || teil.daten[teil.größe - 1] == '\r'))
    {
        teil.größe -= 1;
    }
    if (ist_offen)
    {
        bis_sf_hinzufügen(repl->pspeicher, &repl->offen, '\n');
    }
    for (g64 i = 0; i < teil.größe; ++i)
    {
        bis_sf_hinzufügen(repl->pspeicher, &repl->offen, teil.daten[i]);
    }

    BIS_speicher_marke_t marke = bis_speicher_marke(repl->fspeicher);
    repl_befund_t befund = repl_untersuchen(repl, repl->fspeicher, repl_offene_kopieren(repl));
    bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);

    SPF_repl_ergebnis_t letztes = {0};
    if (befund.offen || befund.rumpf_fehlt)
    {
        repl->wartet_auf_rumpf = befund.rumpf_fehlt && !befund.offen;
        letztes.erfolgreich = true;
        letztes.unvollständig = true;
    }
    else
    {
        letztes = spf_repl_abschließen(repl, ausgabe, ausgabe_puffer);
    }
    letztes.erfolgreich = letztes.erfolgreich && vorher_erfolgreich;
    letztes.fehler_anzahl += vorher_fehler;
    return letztes;
}

#include "spf/repl_farben.c"
#include "spf/repl_terminal.c"
