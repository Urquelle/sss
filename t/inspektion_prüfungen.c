#include "inspektion_prüfungen.h"

#include "spf/bau.h"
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
