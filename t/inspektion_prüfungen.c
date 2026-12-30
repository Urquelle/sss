#include "inspektion_prüfungen.h"

#include "spf/bau.h"
#include "spf/inspektor.h"
#include "spf/ir.h"
#include "spf/opt.h"
#include "spf/quelle.h"
#include "spf/vm.h"

#include <string.h>

// Zeilen und Spalten darin stehen in den Prüfungen; beim Ändern dort anpassen
static const char* inspektion_programm =
    "Teile || (a | G32; b | G32) -> G32\n"      //  1
    "{\n"                                       //  2
    "    ergebnis |= a : b.\n"                  //  3
    "    ergo ergebnis.\n"                      //  4
    "}\n"                                       //  5
    "\n"                                        //  6
    "Ausführen || () -> G32\n"                  //  7
    "{\n"                                       //  8
    "    x |= 1.\n"                             //  9
    "    für i | 0..3\n"                        // 10
    "    {\n"                                   // 11
    "        x |= i * 2.\n"                     // 12
    "        #ausgabe x\n"                      // 13
    "    }\n"                                   // 14
    "    c; d |= Paar(x).\n"                    // 15
    "    ergo Teile(c; d).\n"                   // 16
    "}\n"                                       // 17
    "\n"                                        // 18
    "Paar || (n | G32) -> (G32; G32)\n"         // 19
    "{\n"                                       // 20
    "    ergo n; n - 1.\n"                      // 21
    "}\n";                                      // 22

Inspektion_Prüfer
inspektion_prüfer(void)
{
    return (Inspektion_Prüfer){0};
}

static void
inspektion_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Inspektion_Prüfer* prüfer,
    BIS_text_t name,
    Inspektion_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
inspektion_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer, FILE* ausgabe)
{
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektion: Quellorte je Anweisung"), inspektion_prüfer_orte_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektion: Variablen und ihre Gültigkeit"), inspektion_prüfer_variablen_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektion: Orte und Variablen nach dem Optimieren"), inspektion_prüfer_optimierer_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektion: Quellstelle eines Laufzeitfehlers"), inspektion_prüfer_fehlerstelle_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: Haltepunkte, Bedingungen und Protokollpunkte"), inspektion_prüfer_haltepunkte_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: Schritte und Aufrufstapel"), inspektion_prüfer_schritte_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: Werte ansehen"), inspektion_prüfer_werte_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: Ausdrücke und Ändern"), inspektion_prüfer_ausdrücke_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: Routinen in Ausdrücken rufen"), inspektion_prüfer_aufrufe_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: Pause, Laufzeitfehler, Übersetzungsfehler und Trennen"), inspektion_prüfer_ablauf_prüfen, ausgabe);
    inspektion_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Inspektor: aufgegebene Fäden nach dem Ende"), inspektion_prüfer_aufgegeben_prüfen, ausgabe);
}

// Übersetzt für die VM; das Artefakt lebt so lange wie `sp`
static SPF_vm_programm_t*
inspektion_übersetzen(SPF_schöpfer_t* lokal, const char* quelltext, g32 opt, w32 inspektion, SPF_bau_ergebnis_t* erg)
{
    BIS_text_t inhalt = bis_text((char*)quelltext);
    SPF_bau_einstellungen_t e = { .opt = opt, .inspektion = inspektion };
    *erg = spf_bau_übersetzen(lokal, &e, bis_text("inspektion.sss"), &inhalt);
    return erg->art == SPF_BAU_BEREIT ? erg->artefakt : NULL;
}

static g32
inspektion_zeile(SPF_ir_modul_t* modul, SPF_ir_ort_t ort)
{
    g32 zeile = 0;
    g32 spalte = 0;
    spf_ir_ort_auflösen(modul, ort, &zeile, &spalte);
    return zeile;
}

Prüfung_Ergebnis
inspektion_prüfer_orte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;

    // Der Zeilenzeiger geht vorwärts, rückwärts und über Umlaute hinweg
    BIS_text_t text = bis_text("eins\nzwöi x\n\nvier");
    SPF_quelle_zeiger_t zeiger = {0};
    const g32 stellen[][3] = { {0, 1, 1}, {17, 4, 4}, {11, 2, 6}, {13, 3, 1}, {4, 1, 5}, {5, 2, 1}, {12, 2, 7}, {-1, 0, 0}, {18, 4, 5}, {19, 0, 0} };
    for (n64 i = 0; i < sizeof(stellen) / sizeof(stellen[0]); ++i)
    {
        g32 zeile = 0;
        g32 spalte = 0;
        spf_quelle_zeiger_setzen(&zeiger, text, stellen[i][0], &zeile, &spalte);
        TEST_ANNAHME_GL_G32(stellen[i][1], zeile, "Zeile des Zeilenzeigers");
        TEST_ANNAHME_GL_G32(stellen[i][2], spalte, "Spalte des Zeilenzeigers");
    }

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, schöpfer->bs);
    SPF_bau_ergebnis_t bau;
    SPF_vm_programm_t* prog = inspektion_übersetzen(&lokal, inspektion_programm, -1, false, &bau);
    TEST_ANNAHME(prog != NULL, "Das Programm muss übersetzen");
    SPF_ir_modul_t* modul = prog->modul;
    TEST_ANNAHME(bis_sf_anzahl(&prog->orte) == bis_sf_anzahl(&prog->befehle), "Jeder VM-Befehl hat einen Ort");

    SPF_ir_routine_t* r = spf_ir_routine_suchen(modul, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(7, inspektion_zeile(modul, r->ort), "Zeile der Deklaration");
    w32 gesehen[23] = {0};
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            g32 zeile = inspektion_zeile(modul, a->ort);
            TEST_ANNAHME(zeile >= 9 && zeile <= 16, "Jede Anweisung hat einen Ort im Rumpf");
            gesehen[zeile] = true;
            // Der Schrittteil der Schleife gehört zur Schleife, nicht zur letzten Anweisung im Rumpf
            if (bis_text_ist_gleich(b->name, bis_text("für_schritt")))
            {
                TEST_ANNAHME_GL_G32(10, zeile, "Zeile des Schleifenschritts");
            }
        }
    }
    TEST_ANNAHME(gesehen[9] && gesehen[10] && gesehen[12] && gesehen[13] && gesehen[15] && gesehen[16],
        "Jede Anweisung des Rumpfs kommt vor");
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_variablen_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, schöpfer->bs);
    SPF_bau_ergebnis_t bau;
    SPF_vm_programm_t* prog = inspektion_übersetzen(&lokal, inspektion_programm, -1, false, &bau);
    TEST_ANNAHME(prog != NULL, "Das Programm muss übersetzen");

    static const struct
    {
        const char* routine;
        const char* name;
        w32 parameter;
        g32 von;
        g32 bis;
    } erwartet[] = {
        { "Teile", "a", true, 1, 5 },
        { "Teile", "b", true, 1, 5 },
        { "Teile", "ergebnis", false, 3, 5 },
        { "Ausführen", "x", false, 9, 17 },
        { "Ausführen", "i", false, 11, 14 },
        { "Ausführen", "x", false, 12, 14 }, // verdeckt das äußere
        { "Ausführen", "c", false, 15, 17 },
        { "Ausführen", "d", false, 15, 17 },
        { "Paar", "n", true, 19, 22 },
    };
    const char* vorige = "";
    n64 stelle = 0;
    for (n64 i = 0; i < sizeof(erwartet) / sizeof(erwartet[0]); ++i)
    {
        SPF_ir_routine_t* r = spf_ir_routine_suchen(prog->modul, bis_text((char*)erwartet[i].routine));
        stelle = strcmp(vorige, erwartet[i].routine) == 0 ? stelle + 1 : 0;
        vorige = erwartet[i].routine;
        TEST_ANNAHME(stelle < bis_sf_anzahl(&r->variablen), "Variable fehlt");
        const SPF_ir_variable_t* v = bis_sf_element(&r->variablen, stelle);
        TEST_ANNAHME(bis_text_ist_gleich(bis_text((char*)erwartet[i].name), v->name), "Name der Variablen");
        TEST_ANNAHME(v->ist_parameter == erwartet[i].parameter, "Parameter oder Variable");
        TEST_ANNAHME(v->datentyp != NULL && v->datentyp->größe == 4, "Datentyp der Variablen");
        TEST_ANNAHME(v->adresse != SPF_IR_WERT_UNGÜLTIG, "Ohne Optimierung hat jede Variable einen Platz");
        TEST_ANNAHME_GL_G32(erwartet[i].von, inspektion_zeile(prog->modul, (SPF_ir_ort_t){v->quelle, v->von}), "Beginn der Gültigkeit");
        TEST_ANNAHME_GL_G32(erwartet[i].bis, inspektion_zeile(prog->modul, (SPF_ir_ort_t){v->quelle, v->bis}), "Ende der Gültigkeit");
    }
    SPF_ir_routine_t* haupt = spf_ir_routine_suchen(prog->modul, bis_text("Ausführen"));
    TEST_ANNAHME_GL_G32(5, (g32)bis_sf_anzahl(&haupt->variablen), "Anzahl der Variablen");
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_optimierer_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, schöpfer->bs);

    for (g32 stufe = SPF_OPT_STUFE_O1; stufe <= SPF_OPT_STUFE_OS; ++stufe)
    {
        SPF_bau_ergebnis_t bau;
        SPF_vm_programm_t* prog = inspektion_übersetzen(&lokal, inspektion_programm, stufe, false, &bau);
        TEST_ANNAHME(prog != NULL, "Das Programm muss übersetzen");
        SPF_ir_routine_t* r = spf_ir_routine_suchen(prog->modul, bis_text("Ausführen"));
        w32 eingebettet = false;
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                g32 zeile = inspektion_zeile(prog->modul, a->ort);
                TEST_ANNAHME(zeile > 0, "Jede Anweisung behält ihren Ort");
                // Eingebetteter Code zeigt auf die Routine, aus der er stammt
                eingebettet = eingebettet || zeile < 5 || zeile > 18;
            }
        }
        TEST_ANNAHME(eingebettet == (stufe != SPF_OPT_STUFE_O1), "Ort eingebetteter Anweisungen");
        for (n64 vi = 0; vi < bis_sf_anzahl(&r->variablen); ++vi)
        {
            const SPF_ir_variable_t* v = bis_sf_element(&r->variablen, vi);
            w32 vorhanden = v->adresse == SPF_IR_WERT_UNGÜLTIG;
            for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke) && !vorhanden; ++bi)
            {
                SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
                for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
                {
                    const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                    vorhanden = vorhanden || (a->op == SPF_IR_OP_ALLOKA && a->ziel == v->adresse);
                }
            }
            TEST_ANNAHME(vorhanden, "Eine Variable zeigt nie auf einen aufgelösten Platz");
        }
        TEST_ANNAHME_GL_G32(SPF_IR_WERT_UNGÜLTIG, bis_sf_element(&r->variablen, 0)->adresse, "`x` liegt nur in Registern");
    }

    // --inspektion geht vor: alle Variablen behalten ihren Platz
    SPF_bau_ergebnis_t bau;
    SPF_vm_programm_t* prog = inspektion_übersetzen(&lokal, inspektion_programm, SPF_OPT_STUFE_O2, true, &bau);
    TEST_ANNAHME(prog != NULL, "Das Programm muss übersetzen");
    SPF_ir_routine_t* r = spf_ir_routine_suchen(prog->modul, bis_text("Ausführen"));
    for (n64 vi = 0; vi < bis_sf_anzahl(&r->variablen); ++vi)
    {
        TEST_ANNAHME(bis_sf_element(&r->variablen, vi)->adresse != SPF_IR_WERT_UNGÜLTIG, "Mit --inspektion bleibt der Platz");
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_fehlerstelle_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, schöpfer->bs);
    // Paar(1) liefert 1; 0, Teile dividiert also durch Null; das gilt auch eingebettet und im Maschinencode
    for (g32 stufe = SPF_OPT_STUFE_O0; stufe <= SPF_OPT_STUFE_O2; ++stufe)
    {
        for (g32 schwelle = 0; schwelle < 2; ++schwelle)
        {
            SPF_bau_ergebnis_t bau;
            SPF_vm_programm_t* prog = inspektion_übersetzen(&lokal, inspektion_programm, stufe, false, &bau);
            TEST_ANNAHME(prog != NULL, "Das Programm muss übersetzen");
            SPF_ausgabe_puffer_t puffer = {0};
            bis_sf_init(&puffer);
            SPF_backend_optionen_t opt = { .ausgabe_puffer = &puffer, .jit_schwelle = schwelle };
            SPF_backend_ergebnis_t lauf = spf_vm_ausführen(&sp, prog, bis_text("Ausführen"), opt);
            TEST_ANNAHME(!lauf.erfolgreich, "Division durch Null");
            TEST_ANNAHME(bis_text_ist_gleich(bis_text("inspektion.sss"), lauf.fehler_stelle.datei), "Datei des Fehlers");
            TEST_ANNAHME_GL_G32(3, lauf.fehler_stelle.zeile, "Zeile des Fehlers");
            TEST_ANNAHME_GL_G32(17, lauf.fehler_stelle.spalte, "Spalte des Fehlers");
        }
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// --- Inspektor: ein Gespräch nach Drehbuch ---

#define INSPEKTOR_BEISPIEL "d/beispiel_inspektor.sss" // Zeilennummern in den Prüfungen meinen diese Datei

typedef struct Inspektion_Gespräch
{
    const char* const* drehbuch; // Anfragen bis NULL; mit '!' davor kommt eine an, während das Programm läuft
    n64 stelle;
    g32 seq;
    char anfrage[2048];
    BIS_json_schreiber_t mitschrift; // was der Inspektor geschickt hat, eine Nachricht je Zeile
} Inspektion_Gespräch;

static w32
inspektion_gespräch_lesen(void* kontext, w32 warten, BIS_text_t* nachricht, w32* zu)
{
    Inspektion_Gespräch* g = (Inspektion_Gespräch*)kontext;
    const char* zeile = g->drehbuch[g->stelle];
    *zu = zeile == NULL;
    if (zeile == NULL || (!warten && zeile[0] != '!'))
    {
        return false;
    }
    g->stelle += 1;
    // "befehl {argumente}"
    zeile += zeile[0] == '!';
    const char* argumente = strchr(zeile, ' ');
    int länge = argumente != NULL ? (int)(argumente - zeile) : (int)strlen(zeile);
    int n = snprintf(g->anfrage, sizeof(g->anfrage), "{\"seq\":%d,\"type\":\"request\",\"command\":\"%.*s\",\"arguments\":%s}",
        ++g->seq, länge, zeile, argumente != NULL ? argumente + 1 : "{}");
    *nachricht = (BIS_text_t){ .daten = g->anfrage, .größe = n, .länge = 0 };
    return true;
}

static void
inspektion_gespräch_schreiben(void* kontext, BIS_text_t nachricht)
{
    Inspektion_Gespräch* g = (Inspektion_Gespräch*)kontext;
    bis_json_schreiber_roh(&g->mitschrift, nachricht.daten, nachricht.größe);
    bis_json_schreiber_zeichen(&g->mitschrift, '\n');
}

// Führt das Gespräch; jede Erwartung (bis NULL) muss in der Mitschrift hinter der vorigen stehen.
// Liefert die erste, die fehlt, sonst NULL
static const char*
inspektion_gespräch_führen(
    BIS_betriebssystem_t bs, const char* const* drehbuch, const char* const* erwartet, w32* geht_nicht)
{
    Inspektion_Gespräch g = { .drehbuch = drehbuch };
    bis_json_schreiber_init(&g.mitschrift, bs);
    FILE* ausgabe = tmpfile();
    SPF_inspektor_leitung_t leitung = { .kontext = &g, .Lesen = inspektion_gespräch_lesen,
        .Schreiben = inspektion_gespräch_schreiben, .programm_ausgabe = ausgabe };
    SPF_inspektor_vorgabe_t vorgabe = { .aufruf_ns = 200000000 };
    *geht_nicht = ausgabe == NULL || spf_inspektor_ausführen(bs, &leitung, &vorgabe) != 0;
    if (ausgabe != NULL)
    {
        fclose(ausgabe);
    }

    bis_json_schreiber_zeichen(&g.mitschrift, '\0');
    const char* stelle = g.mitschrift.daten;
    const char* fehlt = NULL;
    for (n64 n = 0; erwartet[n] != NULL && fehlt == NULL; ++n)
    {
        const char* fund = strstr(stelle, erwartet[n]);
        fehlt = fund == NULL ? erwartet[n] : NULL;
        stelle = fund != NULL ? fund + strlen(erwartet[n]) : stelle;
    }
    if (fehlt != NULL)
    {
        fprintf(stderr, "Es fehlt: %s\nab hier: %s\n", fehlt, stelle);
    }
    bis_json_schreiber_zerstören(&g.mitschrift);
    return fehlt;
}

#define INSPEKTION_GESPRÄCH(Drehbuch, Erwartet) \
    do \
    { \
        w32 geht_nicht = false; \
        const char* fehlt = inspektion_gespräch_führen(schöpfer->bs, Drehbuch, Erwartet, &geht_nicht); \
        TEST_ANNAHME(!geht_nicht, "Der Inspektor muss sauber enden"); \
        TEST_ANNAHME(fehlt == NULL, "Eine erwartete Nachricht fehlt, siehe oben"); \
    } while (0)

#define INSPEKTION_START(Datei) "initialize {\"adapterID\":\"sss\"}", "launch {\"program\":\"" Datei "\"}"
#define INSPEKTION_HALT(Datei, Punkte) \
    "setBreakpoints {\"source\":{\"path\":\"" Datei "\"},\"breakpoints\":[" Punkte "]}"

Prüfung_Ergebnis
inspektion_prüfer_haltepunkte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    const char* drehbuch[] = {
        INSPEKTION_START(INSPEKTOR_BEISPIEL),
        // Zeile 34 ist nur eine Klammer, 200 gibt es nicht
        INSPEKTION_HALT(INSPEKTOR_BEISPIEL, "{\"line\":36,\"condition\":\"i == 1\"},{\"line\":38,\"logMessage\":\"erg={erg} {fehlt}\"},"
            "{\"line\":34},{\"line\":200},{\"line\":57,\"hitCondition\":\"2\"},{\"line\":59}"),
        "configurationDone",
        "continue", "continue", "evaluate {\"expression\":\"i\"}", "continue",
        "evaluate {\"expression\":\"i\"}", INSPEKTION_HALT(INSPEKTOR_BEISPIEL, "{\"line\":59}"), "continue", "continue",
        "disconnect", NULL,
    };
    const char* erwartet[] = {
        "\"command\":\"initialize\"", "\"supportsConditionalBreakpoints\":true",
        "\"command\":\"launch\"", "\"event\":\"initialized\"",
        "{\"id\":1,\"verified\":true,\"line\":36}", "{\"id\":2,\"verified\":true,\"line\":38}",
        "{\"id\":3,\"verified\":true,\"line\":35}", "{\"id\":4,\"verified\":false,\"message\"",
        "{\"id\":5,\"verified\":true,\"line\":57}", "{\"id\":6,\"verified\":true,\"line\":59}",
        // i = 0: nur Zeile 35; i = 1: 35 und 36
        "\"event\":\"stopped\"", "\"reason\":\"breakpoint\"", "\"hitBreakpointIds\":[3]",
        "\"hitBreakpointIds\":[3]", "\"hitBreakpointIds\":[1]", "\"result\":\"1\"",
        "\"hitBreakpointIds\":[3]", "\"result\":\"2\"",
        "\"breakpoints\":[{\"id\":7,\"verified\":true,\"line\":59}]", "\"hitBreakpointIds\":[7]",
        "\"event\":\"exited\"", "\"exitCode\":0", "\"event\":\"terminated\"", "\"command\":\"disconnect\"", NULL,
    };
    INSPEKTION_GESPRÄCH(drehbuch, erwartet);

    const char* protokoll[] = {
        INSPEKTION_START(INSPEKTOR_BEISPIEL),
        INSPEKTION_HALT(INSPEKTOR_BEISPIEL, "{\"line\":38,\"logMessage\":\"erg={erg} {fehlt}\"},{\"line\":57,\"condition\":\"fehlt\"}"),
        "configurationDone", "disconnect", NULL,
    };
    const char* protokoll_erwartet[] = {
        "\"output\":\"erg=25 <»fehlt« gibt es hier nicht>\\n\"",
        "Bedingung des Haltepunkts: »fehlt« gibt es hier nicht", "\"hitBreakpointIds\":[2]", NULL,
    };
    INSPEKTION_GESPRÄCH(protokoll, protokoll_erwartet);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_schritte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    const char* drehbuch[] = {
        "initialize", "launch {\"program\":\"" INSPEKTOR_BEISPIEL "\",\"stopOnEntry\":true}", "configurationDone",
        "stackTrace {\"threadId\":1}", "threads",
        "next", "stackTrace {\"threadId\":1}",                  // 44
        "stepIn", "stackTrace {\"threadId\":1}",                // 32 in Summe
        "stepOut", "stackTrace {\"threadId\":1}",               // zurück in 44
        "next", "stackTrace {\"threadId\":1,\"levels\":1}",     // 48; ohne Wert führt 46 nichts aus
        "disconnect", NULL,
    };
    const char* erwartet[] = {
        "\"reason\":\"entry\"", "\"name\":\"Ausführen\"", "\"name\":\"beispiel_inspektor.sss\"", "\"line\":43",
        "\"totalFrames\":1", "\"threads\":[{\"id\":1,\"name\":\"Hauptfaden\"}]",
        "\"reason\":\"step\"", "\"line\":44", "\"totalFrames\":1",
        "\"reason\":\"step\"", "\"name\":\"Summe\"", "\"line\":32", "\"name\":\"Ausführen\"", "\"line\":44", "\"totalFrames\":2",
        "\"reason\":\"step\"", "\"line\":44", "\"totalFrames\":1",
        "\"reason\":\"step\"", "\"line\":48", NULL,
    };
    INSPEKTION_GESPRÄCH(drehbuch, erwartet);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_werte_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    const char* drehbuch[] = {
        INSPEKTION_START(INSPEKTOR_BEISPIEL), INSPEKTION_HALT(INSPEKTOR_BEISPIEL, "{\"line\":57}"), "configurationDone",
        "stackTrace {\"threadId\":1}", "scopes {\"frameId\":1}",
        "variables {\"variablesReference\":1}",
        "variables {\"variablesReference\":2}",
        "variables {\"variablesReference\":99}",
        "disconnect", NULL,
    };
    const char* erwartet[] = {
        "\"line\":57", "\"scopes\":[{\"name\":\"Lokal\"", "\"variablesReference\":1", "\"name\":\"Global\"", "\"variablesReference\":2",
        "\"name\":\"korb\"", "\"value\":\"{ { /name = »Äpfel«; /preis = 3 }; { /name = »Brot«; /preis = 4 }; { /name = »Käse«; /preis = 8 } }\"",
        "\"type\":\"[3]Posten\"",
        "\"name\":\"summe\"", "\"value\":\"25\"", "\"type\":\"G32\"",
        "\"name\":\"mengen\"", "\"value\":\"(2) { 2; 7 }\"", "\"type\":\"Liste[G32]\"",
        "\"name\":\"lager\"", "\"value\":\"(1)",
        "\"name\":\"zustand\"", "\"value\":\"/Verschickt { /tage = 2; /paket = »P-17« }\"",
        "\"name\":\"teuerster\"", "(Posten)\"", "\"type\":\"*dyn Bewertbar\"",
        "\"name\":\"gewicht\"", "\"value\":\"1,25\"",
        "\"name\":\"rabatt\"", "\"value\":\"5\"",
        "\"success\":false", NULL,
    };
    INSPEKTION_GESPRÄCH(drehbuch, erwartet);

    // Bündel zeigen ihre Bahnen, Masken Wahrheitswerte
    const char* bündel[] = {
        INSPEKTION_START("d/beispiel_buendel.sss"), INSPEKTION_HALT("d/beispiel_buendel.sss", "{\"line\":53}"), "configurationDone",
        "stackTrace {\"threadId\":1}", "scopes {\"frameId\":1}", "variables {\"variablesReference\":1}",
        "variables {\"variablesReference\":3}",
        "evaluate {\"expression\":\"b[1] + 2\"}", "evaluate {\"expression\":\"groß[3]\"}", "evaluate {\"expression\":\"b[4]\"}",
        "disconnect", NULL,
    };
    const char* bündel_erwartet[] = {
        "\"line\":53", "\"name\":\"b\"", "\"value\":\"{ 3,0; 5,0; 7,0; 9,0 }\"", "\"type\":\"Bündel[D32;4]\"",
        "\"name\":\"groß\"", "\"value\":\"{ unwahr; unwahr; wahr; wahr }\"",
        "\"name\":\"[2]\"", "\"value\":\"7,0\"",
        "\"result\":\"7,0\"", "\"result\":\"wahr\"", "Der Index liegt außerhalb", NULL,
    };
    INSPEKTION_GESPRÄCH(bündel, bündel_erwartet);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_ausdrücke_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct { const char* ausdruck; const char* ergebnis; } fälle[] = {
        { "summe * 2 + 1", "\"result\":\"51\"" },
        { "korb[1]/name", "\"result\":\"»Brot«\"" },
        { "korb[1]/name == »Brot«", "\"result\":\"wahr\"" },
        { "korb/länge", "\"result\":\"3\"" },
        { "korb[3]", "Der Index liegt außerhalb" },
        { "mengen[1]", "\"result\":\"7\"" },
        { "lager[»Brot«]", "\"result\":\"12\"" },
        { "lager[»Käse«]", "Diesen Schlüssel gibt es nicht" },
        { "zustand == /Verschickt", "\"result\":\"wahr\"" },
        { "zustand == /Fort", "»Fort«" },
        { "teuerster/preis", "\"result\":\"8\"" },
        { "(*teuerster)/name", "\"result\":\"»Käse«\"" },
        { "(&summe) == (&summe)", "\"result\":\"wahr\"" },
        { "gewicht * 2 > 2 ∧ ¬(summe < rabatt)", "\"result\":\"wahr\"" },
        { "-summe : 7", "\"result\":\"-3\"" },
        { "summe : 0", "Division durch null" },
        { "Summe(korb; 1)", "\"result\":\"16\"" },
        { "Summe(korb[0..2]; summe) - summe", "\"result\":\"7\"" },
        { "teuerster/Betrag() + korb[1]/Betrag()", "\"result\":\"12\"" },
        { "lager/Enthält(»Brot«)", "\"result\":\"wahr\"" },
        { "&Summe(korb; 1)", "Dieser Wert hat keine Adresse" },
        { "Summe(korb)", "Es fehlt »aufschlag«" },
        { "Nirgends(1)", "'Nirgends'" },
        { "mengen/Anhängen(9)", "\"result\":\"nichts\"" },
        { "mengen[2]", "\"result\":\"9\"" },
        { "summe +", "\"success\":false" },
        { "nirgends", "»nirgends« gibt es hier nicht" },
    };
    enum { ANZAHL = sizeof(fälle) / sizeof(fälle[0]), KOPF = 5 };
    char anfragen[ANZAHL][256];
    const char* drehbuch[KOPF + ANZAHL + 12] = {
        INSPEKTION_START(INSPEKTOR_BEISPIEL), INSPEKTION_HALT(INSPEKTOR_BEISPIEL, "{\"line\":57}"), "configurationDone",
        "scopes {\"frameId\":1}", // nennt noch keinen Aufruf, also eine Absage
    };
    const char* erwartet[ANZAHL + 12] = { "\"reason\":\"breakpoint\"" };
    for (n64 n = 0; n < ANZAHL; ++n)
    {
        snprintf(anfragen[n], sizeof(anfragen[n]), "evaluate {\"expression\":\"%s\",\"context\":\"watch\"}", fälle[n].ausdruck);
        drehbuch[KOPF + n] = anfragen[n];
        erwartet[1 + n] = fälle[n].ergebnis;
    }
    INSPEKTION_GESPRÄCH(drehbuch, erwartet);

    // Geändertes gilt im Programm: der Lauf endet sonst mit 0
    const char* ändern[] = {
        INSPEKTION_START(INSPEKTOR_BEISPIEL), INSPEKTION_HALT(INSPEKTOR_BEISPIEL, "{\"line\":57}"), "configurationDone",
        "stackTrace {\"threadId\":1}", "scopes {\"frameId\":1}",
        "setVariable {\"variablesReference\":1,\"name\":\"summe\",\"value\":\"rabatt * 20\"}",
        "setVariable {\"variablesReference\":1,\"name\":\"summe\",\"value\":\"3000000000\"}",
        "setVariable {\"variablesReference\":1,\"name\":\"summe\",\"value\":\"wahr\"}",
        "next", "evaluate {\"expression\":\"summe\"}", "continue", "evaluate {\"expression\":\"summe\"}", "disconnect", NULL,
    };
    const char* ändern_erwartet[] = {
        "\"value\":\"100\"", "Die Zahl passt nicht in den Datentyp", "\"success\":false", "\"reason\":\"step\"", "\"result\":\"95\"",
        "\"reason\":\"exception\"", "\"result\":\"95\"", NULL,
    };
    INSPEKTION_GESPRÄCH(ändern, ändern_erwartet);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_aufrufe_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
#define AUFRUFE "e/inspektor_aufrufe.sss" // Zeilennummern unten meinen diesen Text
    static const char* programm =
        "#import \"std/ea.sss\".\n"
        "#import \"std/c.sss\".\n"
        "Parallel || #import \"std/parallel.sss\".\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Paar[T] || schablone { a | T. b | T. }\n"
        "impl[T] Paar[T] { Tausche || (*ego) { c |= ego/a. ego/a = ego/b. ego/b = c. } }\n"
        "Zeigbar || vertrag { Zeig || (*ego) -> Text. } Unter || vertrag | Zeigbar { Mehr || (*ego) -> N64. }\n"
        "impl Zeigbar für Paar[G32] { Zeig || (*ego) -> Text { ergo »ganz«. } } Kiste[T] || schablone { w | T. } "
        "impl[T] Zeigbar für Kiste[T] { Zeig || (*ego) -> Text { ergo »Kiste«. } } "
        "impl[T] Unter für Kiste[T] { Mehr || (*ego) -> N64 { ergo 1. } } "
        "Hinauf || (u | *dyn Unter) -> *dyn Zeigbar { ergo u. } kiste | Kiste[G32] = { /w = 3 }. "
        "Packe || (x | ?T) -> Text { k | Kiste[T] = { /w = x }. ergo Hinauf(&k)/Zeig(). }\n"
        "impl Zeigbar für Paar[D64] { Zeig || (*ego) -> Text { ergo »dezimal«. } }\n"
        "C || fremd »c« { qsort || (daten | [*]G32; anzahl | CGröße; größe | CGröße; vergleich | (*G32; *G32) -> CGanz). }\n"
        "sperre | Parallel/Sperre.\n"
        "Art || (x | G32) -> Text { ergo »Ganzzahl«. }\n"
        "Art || (x | D64) -> Text { ergo »Dezimal«. }\n"
        "Größeres || (a | ?T; b | T) -> T { wenn a > b { ergo a. } ergo b. }\n"
        "Name || (x | ?T) -> Text { ergo Selbst/Info(T)/name. }\n"
        "Wer || (z | *dyn Zeigbar) -> Text { ergo z/Zeig(). }\n"
        "Dreh || (p | Paar[G32]) -> Paar[G32] { ergo { /a = p/b; /b = p/a }. }\n"
        "Teile || (a | G32; b | G32) -> G32\n"
        "{\n"
        "    ergo a : b.\n"
        "}\n"
        "Endlos || () -> G32 { n | N32 = 0. solange wahr { n = n +% 1. } ergo 0. }\n"
        "Tief || (n | G32) -> G32 { ergo Tief(n + 1) + 1. } Teiler || typ = (G32; G32) -> G32.\n"
        "Sperrt || () { sperre/Sperren(). sperre/Entsperren(). }\n"
        "Arbeit || (zahl | *G32) { *zahl = 1. }\n"
        "Startet || (zahl | *G32) { faden; fehler |= Parallel/Starten(Arbeit; zahl). Parallel/Warten(&faden). }\n"
        "Vergleiche || (a | *G32; b | *G32) -> CGanz\n"
        "{\n"
        "    wenn *a < *b { ergo -1. }\n"
        "    ergo 1.\n"
        "}\n"
        "Größte || () -> G32 { z | [3]G32. z[0] = 4. z[1] = 9. z[2] = 1. C/qsort(z/daten; 3; 4; Vergleiche). ergo z[2]. }\n"
        "Innen || (x | ?T) -> T\n"
        "{\n"
        "    lokal | T = x.\n"
        "    ergo lokal.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    p | Paar[G32] = { /a = 1; /b = 2 }.\n"
        "    q | Paar[D64] = { /a = 1,5; /b = 2,5 }.\n"
        "    @wert |= 6.\n"
        "    sperre/Sperren().\n"
        "    @wert = Innen(@wert).\n"
        "    sperre/Entsperren().\n"
        "    @wert -= p/a.\n"
        "    später |= @wert.\n"
        "    ergo später - 5.\n"
        "}\n";
    FILE* f = fopen(AUFRUFE, "wb");
    TEST_ANNAHME(f != NULL, "Die Hilfsdatei muss sich schreiben lassen");
    fputs(programm, f);
    fclose(f);

    // Ein abgebrochener Aufruf lässt das Programm stehen, wo es stand: der nächste geht wieder, und es endet mit 0
    static const struct { const char* ausdruck; const char* ergebnis; } fälle[] = {
        { "Art(@wert)", "\"result\":\"»Ganzzahl«\"" },
        { "Art(q/a)", "\"result\":\"»Dezimal«\"" },
        { "Größeres(q/a; q/b)", "\"result\":\"2,5\"" },
        { "Größeres(p; p)", "'Ordnung'" },
        { "Größeres(p; p)", "'Ordnung'" },
        { "Größeres(3; 9)", "\"result\":\"9\"" },
        { "Name(q)", "\"result\":\"»Paar[D64]«\"" },
        { "Wer(&p)", "\"result\":\"»ganz«\"" },
        { "Wer(&q)", "\"result\":\"»dezimal«\"" },
        { "Dreh(p)", "\"result\":\"{ /a = 2; /b = 1 }\"" },
        { "Dreh(p)/a + 1", "\"result\":\"3\"" },
        { "p/a", "\"result\":\"1\"" },
        { "q/Tausche()", "\"result\":\"nichts\"" },
        { "q/a", "\"result\":\"2,5\"" },
        { "Teile(1; 0)", "Laufzeitfehler im Aufruf: VM: Division durch Null (inspektor_aufrufe.sss:20)" },
        { "Tief(0)", "Aufruftiefe" },
        { "Endlos()", "dauert zu lange und ist abgebrochen (inspektor_aufrufe.sss:22)" },
        { "Startet(&(p/a))", "laufen keine anderen Fäden" },
        { "Größte()", "\"result\":\"9\"" },
        // Kommazahlen wie bei `#ausgabe`, mit Exponent erst ab 1e20 (sss-sona)
        { "q/a * 4,0", "\"result\":\"10,0\"" },
        { "q/a * 480,0", "\"result\":\"1200,0\"" },
        { "q/a * -20,0", "\"result\":\"-50,0\"" },
        { "q/a : 1000,0", "\"result\":\"0,0025\"" },
        { "Innen(10,0)", "\"result\":\"10,0\"" },
        { "Sperrt()", "auf einen anderen Faden warten" },
        { "Teile(6; 2)", "\"result\":\"3\"" },
        // Erst dieser Ausdruck ruft über Metadaten: die Tabelle bekommt ihre Adressen nachträglich (sss-dzr)
        { "Selbst/KannRufen(Selbst/Info(Endlos); {})", "\"result\":\"unwahr\"" },
        { "Selbst/IstRoutine(Teiler; Selbst/Info(Teile))", "\"result\":\"wahr\"" },
        { "Selbst/AlsRoutine(Teiler; Selbst/Info(Teile))(8; 2)", "\"result\":\"4\"" },
        // Umgewandelt zeigt ein `*dyn` weiter seinen Typ; Kiste[N16] und ihre Tabellen entstehen erst mit dem Ausdruck
        { "Hinauf(&kiste)", "(Kiste[G32])" },
        { "Packe(N16(7))", "\"result\":\"»Kiste«\"" },
    };
    enum { ANZAHL = sizeof(fälle) / sizeof(fälle[0]), KOPF = 4 };
    char anfragen[ANZAHL][256];
    const char* drehbuch[KOPF + ANZAHL + 3] = {
        INSPEKTION_START(AUFRUFE), INSPEKTION_HALT(AUFRUFE, "{\"line\":45}"), "configurationDone",
    };
    const char* erwartet[ANZAHL + 3] = { "\"reason\":\"breakpoint\"" };
    for (n64 n = 0; n < ANZAHL; ++n)
    {
        snprintf(anfragen[n], sizeof(anfragen[n]), "evaluate {\"expression\":\"%s\",\"context\":\"watch\"}", fälle[n].ausdruck);
        drehbuch[KOPF + n] = anfragen[n];
        erwartet[1 + n] = fälle[n].ergebnis;
    }
    drehbuch[KOPF + ANZAHL] = "continue";
    drehbuch[KOPF + ANZAHL + 1] = "disconnect";
    erwartet[1 + ANZAHL] = "\"exitCode\":0";
    INSPEKTION_GESPRÄCH(drehbuch, erwartet);

    // Haltepunkte im Aufruf, auch in dem, den erst der Ausdruck ausprägt und den C zurückruft; Protokollpunkte
    // schweigen. Zeigen mit der Maus ruft nichts
    const char* halte[] = {
        INSPEKTION_START(AUFRUFE),
        INSPEKTION_HALT(AUFRUFE, "{\"line\":20,\"logMessage\":\"geteilt\"},{\"line\":29},{\"line\":35},{\"line\":46}"),
        "configurationDone", "evaluate {\"expression\":\"Teile(T(8); 2)\"}", "evaluate {\"expression\":\"Innen(1,5)\"}",
        "evaluate {\"expression\":\"Größte()\"}", "continue",
        "evaluate {\"expression\":\"Teile(8; 2)\",\"context\":\"hover\"}",
        "stackTrace {\"threadId\":1}", "scopes {\"frameId\":2}",
        "setVariable {\"variablesReference\":1,\"name\":\"@wert\",\"value\":\"Teile(12; 2)\"}",
        "continue", "disconnect", NULL,
    };
    const char* halte_erwartet[] = {
        "\"reason\":\"breakpoint\"", "\"result\":\"4\"",
        "steht ein Haltepunkt, dort ist er abgebrochen (inspektor_aufrufe.sss:35)",
        "steht ein Haltepunkt, dort ist er abgebrochen (inspektor_aufrufe.sss:29)", "\"reason\":\"breakpoint\"",
        "Beim Zeigen mit der Maus", "\"value\":\"6\"", "\"exitCode\":0", NULL,
    };
    INSPEKTION_GESPRÄCH(halte, halte_erwartet);

    // Bedingung und Protokollpunkt; auch eine Bedingung, deren Aufruf scheitert, hält an
    const char* bedingt[] = {
        INSPEKTION_START(AUFRUFE),
        INSPEKTION_HALT(AUFRUFE, "{\"line\":43,\"condition\":\"Teile(@wert; 2) == 4\"},"
            "{\"line\":44,\"logMessage\":\"halb {Teile(@wert; 2)}\"},{\"line\":45,\"condition\":\"Teile(@wert; 2) == 3\"},"
            "{\"line\":46,\"condition\":\"Teile(1; 0) == 3\"}"),
        "configurationDone", "stackTrace {\"threadId\":1}", "continue", "continue", "disconnect", NULL,
    };
    const char* bedingt_erwartet[] = {
        "halb 3", "\"reason\":\"breakpoint\"", "\"line\":45", "Division durch Null", "\"reason\":\"breakpoint\"",
        "\"exitCode\":0", NULL,
    };
    INSPEKTION_GESPRÄCH(bedingt, bedingt_erwartet);
    remove(AUFRUFE);
#undef AUFRUFE
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
inspektion_prüfer_ablauf_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
#define ENDLOS "e/inspektor_endlos.sss"
#define FALSCH "e/inspektor_falsch.sss"
    static const struct { const char* pfad; const char* inhalt; } dateien[] = {
        { ENDLOS, "Ausführen || () -> G32\n{\n    n | N64 = 0.\n    solange wahr\n    {\n        n = n +% 1.\n    }\n    ergo 0.\n}\n" },
        { FALSCH, "Ausführen || () -> G32\n{\n    ergo fehlt.\n}\n" },
    };
    for (n64 n = 0; n < sizeof(dateien) / sizeof(dateien[0]); ++n)
    {
        FILE* f = fopen(dateien[n].pfad, "wb");
        TEST_ANNAHME(f != NULL, "Die Hilfsdatei muss sich schreiben lassen");
        fputs(dateien[n].inhalt, f);
        fclose(f);
    }

    // Eine Pause kommt an, während das Programm läuft; Trennen beendet es
    const char* pause[] = {
        INSPEKTION_START(ENDLOS), "configurationDone", "!stackTrace {\"threadId\":1}", "!pause",
        "evaluate {\"expression\":\"n > 100\"}", "continue", "!terminate", "disconnect", NULL,
    };
    const char* pause_erwartet[] = {
        "Das Programm steht gerade nicht", "\"command\":\"pause\"", "\"reason\":\"pause\"", "\"result\":\"wahr\"",
        "\"command\":\"terminate\"", "\"event\":\"terminated\"", "\"command\":\"disconnect\"", NULL,
    };
    INSPEKTION_GESPRÄCH(pause, pause_erwartet);

    // Ohne weitere Nachricht: die Leitung ist zu
    const char* zu[] = { INSPEKTION_START(ENDLOS), INSPEKTION_HALT(ENDLOS, "{\"line\":6}"), "configurationDone", NULL };
    const char* zu_erwartet[] = { "\"reason\":\"breakpoint\"", "\"event\":\"terminated\"", NULL };
    INSPEKTION_GESPRÄCH(zu, zu_erwartet);

    const char* falsch[] = { INSPEKTION_START(FALSCH), "disconnect", NULL };
    const char* falsch_erwartet[] = {
        "\"category\":\"stderr\"", "inspektor_falsch.sss:3:", "\"success\":false", "\"command\":\"launch\"",
        "\"command\":\"disconnect\"", NULL,
    };
    INSPEKTION_GESPRÄCH(falsch, falsch_erwartet);
    remove(ENDLOS);
    remove(FALSCH);
#undef ENDLOS
#undef FALSCH
    return prüfung_ergebnis_erfolg();
}

// Hier lag eben noch der Inspektor; ein später Zugriff darauf soll sicher auffallen
static __attribute__((noinline)) void
inspektion_stapel_überschreiben(void)
{
    volatile n8 platz[64 * 1024];
    for (size_t n = 0; n < sizeof(platz); ++n)
    {
        platz[n] = 0xCD;
    }
}

// Hängende Fäden gibt die VM nach 2 s auf: einmal einen Faden, einmal `Ausführen` selbst.
// Beide kehren erst zurück, wenn der Inspektor schon beendet ist.
Prüfung_Ergebnis
inspektion_prüfer_aufgegeben_prüfen(SPF_schöpfer_t* schöpfer, Inspektion_Prüfer* prüfer)
{
    (void)prüfer;
#define HÄNGEND "e/inspektor_aufgegeben.sss"
#define HÄNGEND_KOPF "P || #import \"std/parallel.sss\".\n"
    static const char* const programme[] = {
        HÄNGEND_KOPF "S || (x | *G32) { P/Schlafen(2600). *x = 2. }\n"
            "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(S; &z). P/Schlafen(50). annahme(z == 9). ergo 0. }\n",
        HÄNGEND_KOPF "B || (x | *G32) { annahme(*x == 9). }\n"
            "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(B; &z). P/Schlafen(2600). P/Warten(&f). ergo 0. }\n",
    };
    for (size_t n = 0; n < sizeof(programme) / sizeof(programme[0]); ++n)
    {
        FILE* f = fopen(HÄNGEND, "wb");
        TEST_ANNAHME(f != NULL, "Die Hilfsdatei muss sich schreiben lassen");
        fputs(programme[n], f);
        fclose(f);

        const char* drehbuch[] = { INSPEKTION_START(HÄNGEND), "configurationDone", "continue", "disconnect", NULL };
        const char* erwartet[] = {
            "\"reason\":\"exception\"", "Annahme", "\"event\":\"exited\"", "\"exitCode\":1", "\"event\":\"terminated\"",
            "\"command\":\"disconnect\"", NULL,
        };
        INSPEKTION_GESPRÄCH(drehbuch, erwartet);
        inspektion_stapel_überschreiben();
        bis_bs_schlafen_ms(1000);
    }
    remove(HÄNGEND);
#undef HÄNGEND
#undef HÄNGEND_KOPF
    return prüfung_ergebnis_erfolg();
}
