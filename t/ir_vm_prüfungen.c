#include "ir_vm_prüfungen.h"

#include "spf/backend.h"
#include "spf/comptime.h"
#include "spf/ir.h"
#include "spf/lexer.h"
#include "spf/repl.h"
#include "spf/semantik.h"
#include "spf/senker.h"
#include "spf/syntax.h"
#include "spf/vm.h"
#include "spf/vm_fremd.h"
#include "spf/zone.h"

#include <math.h>
#include <string.h>

typedef struct QS_e2e_ergebnis_t QS_e2e_ergebnis_t;
struct QS_e2e_ergebnis_t
{
    w32 kompilierung_ok;
    g32 diagnose_anzahl;
    SPF_ir_modul_t* ir_modul;
    SPF_backend_ergebnis_t vm_ergebnis;
    BIS_text_t ausgabe_text;
};

static QS_e2e_ergebnis_t
qs_e2e_ausführen_mit_modus(
    SPF_schöpfer_t* schöpfer,
    const char* dateiname,
    const char* quelltext,
    n64 max_schritte,
    SPF_sicherheits_modus_e sicherheits_modus)
{
    QS_e2e_ergebnis_t erg = {0};
    BIS_speicher_t* sp = schöpfer->pspeicher;

    // Je Programm ein eigener Schöpfer wie in sss: Der Modulspeicher gehört zu genau einer Übersetzung
    SPF_schöpfer_t* eigener = sp->Anfordern(sp, sizeof(SPF_schöpfer_t));
    *eigener = spf_schöpfer(sp, schöpfer->fspeicher, schöpfer->bs);
    schöpfer = eigener;

    SPF_diagnostik_t* diag = spf_diagnostik(sp);

    SPF_lexer_t* lexer = spf_lexer(sp, bis_text((char*)dateiname), bis_text((char*)quelltext));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    spf_diagnostik_übernehmen(sp, diag, &lexer->diagnostik);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text((char*)dateiname), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);

    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    sem_system_zone_init(sp, system);
    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), system);

    SEM_t* sem = sem_neu(sp, asb, system, global);
    sem_starten(schöpfer, sem, true);
    spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);

    if (spf_diagnostik_hat_abbruchgrund(*diag))
    {
        erg.kompilierung_ok = false;
        erg.diagnose_anzahl = bis_feld_anzahl(diag->meldungen);
        return erg;
    }

    SPF_ausgabe_puffer_t puffer = {0};
    bis_sf_init(&puffer);

    SPF_comptime_optionen_t ct_opt = {
        .max_schritte = max_schritte > 0 ? max_schritte : SPF_COMPTIME_STANDARD_FUEL,
        .ausgabe = NULL,
        .ausgabe_puffer = &puffer,
    };
    if (!spf_comptime_ausführen(sp, schöpfer, asb, sem, ct_opt))
    {
        spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);
        erg.kompilierung_ok = false;
        erg.diagnose_anzahl = bis_feld_anzahl(diag->meldungen);
        return erg;
    }

    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, schöpfer, asb, sem);
    senker->sicherheits_modus = sicherheits_modus;
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    erg.ir_modul = modul;

    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(sp, modul, diag);
    if (artefakt == NULL)
    {
        erg.kompilierung_ok = false;
        erg.diagnose_anzahl = bis_feld_anzahl(diag->meldungen);
        return erg;
    }

    erg.kompilierung_ok = true;
    erg.diagnose_anzahl = 0;

    SPF_backend_optionen_t vm_opt = {
        .max_schritte = max_schritte,
        .speicher_größe = 0,
        .ausgabe = NULL,
        .ausgabe_puffer = &puffer,
    };
    erg.vm_ergebnis = vm.Ausführen(sp, artefakt, bis_text("Ausführen"), vm_opt);

    n64 p_len = bis_sf_anzahl(&puffer);
    char* text_buf = (char*)sp->Anfordern(sp, (g64)p_len + 1);
    for (n64 i = 0; i < p_len; ++i)
    {
        text_buf[i] = bis_sf_wert(&puffer, i);
    }
    text_buf[p_len] = '\0';
    erg.ausgabe_text = bis_text(text_buf);

    return erg;
}

static QS_e2e_ergebnis_t
qs_e2e_ausführen(SPF_schöpfer_t* schöpfer, const char* dateiname, const char* quelltext, n64 max_schritte)
{
    return qs_e2e_ausführen_mit_modus(schöpfer, dateiname, quelltext, max_schritte, SPF_SICHERHEIT_DEBUG);
}

// Eigener Speicher je Lauf: Prüfungen, die oft std/ea.sss übersetzen, würden sonst sehr viel
// Speicher ansammeln. Vom Ergebnis bleiben nur Status, Zahlenwert und Ausgabetext gültig.
static QS_e2e_ergebnis_t
qs_e2e_isoliert(
    SPF_schöpfer_t* schöpfer,
    const char* dateiname,
    const char* quelltext,
    SPF_sicherheits_modus_e sicherheits_modus)
{
    BIS_speicher_t eigener = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&eigener, &eigener, schöpfer->bs);
    QS_e2e_ergebnis_t erg = qs_e2e_ausführen_mit_modus(&lokal, dateiname, quelltext, 0, sicherheits_modus);

    char* text = (char*)schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, (g64)erg.ausgabe_text.größe + 1);
    if (erg.ausgabe_text.größe > 0)
    {
        memcpy(text, erg.ausgabe_text.daten, (size_t)erg.ausgabe_text.größe);
    }
    text[erg.ausgabe_text.größe] = '\0';
    erg.ausgabe_text = bis_text(text);
    erg.ir_modul = NULL;
    erg.vm_ergebnis.fehler_text = bis_text("");
    bis_speicher_arena_zerstören(&eigener);
    return erg;
}

static Prüfung_Ergebnis
ir_vm_prüfer_für_über_sammlungen_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // Früher liefen diese Schleifen nie (Feld, Sicht, Klammern) oder sahen »es« nicht
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "für.sss",
        "Sicht || (w | []G32) -> G32 { s | G32 = 0. für x | w { s += x. } ergo s. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    f | [3]G32 = { 1; 2; 3 }.\n"
        "    s | G32 = 0.\n"
        "    für w | f { s += w. }\n"            // 6
        "    s += Sicht(f).\n"                   // 12
        "    für f { s += es. }\n"               // 18
        "    für 1..=3 { s += es. }\n"            // 24
        "    für i | (1..=3) { s += i. }\n"       // 30
        "    leer | []G32.\n"
        "    für w | leer { s += 1000. }\n"
        "    für a | f { für b | f { s += a * b. } }\n" // 30 + 36
        "    ergo s.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Schleifen über Sammlungen müssen übersetzen");
    TEST_ANNAHME_GL_G32(66, (g32)e.vm_ergebnis.rückgabe_ganz, "Summe aller Schleifen");

    // `a..b` ist halboffen, `a..=b` schließt das Ende ein, auch beim größten Wert eines Typs
    QS_e2e_ergebnis_t g = qs_e2e_ausführen(schöpfer, "für_grenzen.sss",
        "Zähle || (a | N8; b | N8) -> G32 { n | G32 = 0. für i | a..=b { n += 1. } ergo n. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    s | G32 = 0.\n"
        "    für i | 0..4 { s += 1. }\n"                     // 4
        "    für i | 0..=4 { s += 10. }\n"                   // 54
        "    für i | 3..3 { s += 1000. }\n"
        "    für i | 5..0 { s += 1000. }\n"
        "    für i | 5..=0 { s += 1000. }\n"
        "    für i | 3..=3 { s += 100. }\n"                  // 154
        "    s += Zähle(250; 255) * 1000.\n"                 // 6154
        "    für i | 0..=9 { wenn i == 9 { weiter. } }\n"    // `weiter` im letzten Durchgang
        "    ergo s.\n"
        "}\n",
        100000);
    TEST_ANNAHME_GL_G32(1, g.kompilierung_ok, "Bereiche müssen übersetzen");
    TEST_ANNAHME_GL_G32(1, g.vm_ergebnis.erfolgreich, "Bereichsschleifen müssen enden");
    TEST_ANNAHME_GL_G32(6154, (g32)g.vm_ergebnis.rückgabe_ganz, "Grenzen der Bereiche");

    static const char* const fehlerhaft[] = {
        "Ausführen || () { n | G32 = 3. für i | n { } }",
        "Ausführen || () { t | Text = »a«. für z | t { } }",
        "Ausführen || () { a | [2]G32. für w | a { w = 5. } }",
        "Ausführen || () { a | [2]G32. für a { es = 5. } }",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehlerhaft) / sizeof(fehlerhaft[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "für_fehler.sss", fehlerhaft[i], 0);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Fehlerhafte Schleife muss abgelehnt werden");
    }

    return prüfung_ergebnis_erfolg();
}

static w32 qs_fremd_meldet(BIS_betriebssystem_t bs, const char* quelle, const char* teil);

// Teilsichten `b[a..c]` (sss-zoe): Werte, Grenzen und Meldungen
static Prüfung_Ergebnis
ir_vm_prüfer_teilsicht_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    static const char quelle[] =
        "Summe || (w | []G32) -> G32 { s | G32 = 0. für x | w { s = s * 10 + x. } ergo s. }\n"
        "Rest || (w | []?T) -> []T { ergo w[1..]. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    b | [5]G32 = { 1; 2; 3; 4; 5 }.\n"
        "    #ausgabe Summe(b[1..3])\n"
        "    #ausgabe Summe(b[1..=3])\n"
        "    #ausgabe Summe(b[3..])\n"
        "    #ausgabe Summe(b[..2])\n"
        "    #ausgabe Summe(b[..=2])\n"
        "    #ausgabe Summe(b[..])\n"
        "    #ausgabe b[5..]/länge + b[2..2]/länge\n"
        // Schreiben durch die Sicht, Teilsicht einer Teilsicht, verschiedene Ganzzahltypen
        "    m |= b[1..4].\n"
        "    m[2] = 9.\n"
        "    b[..2][0] += 6.\n"
        "    i | N8 = 1.\n"
        "    #ausgabe Summe(m[i..m/länge])\n"
        "    #ausgabe Summe(Rest(b[..3]))\n"
        "    #ausgabe b\n"
        // Mehrfach-Zeiger, auch vor seinen Anfang
        "    p | [*]G32 = b/daten + 2.\n"
        "    #ausgabe Summe(p[-1..=1])\n"
        "    t | Text = »Hallo«.\n"
        "    #ausgabe t[1..3]\n"
        "    #ausgabe #! »Hallo Welt«[6..]/länge\n"
        "    für x | b[1..=2] { #ausgabe x\n }\n"
        "    ergo 0.\n"
        "}\n";
    static const char erwartet[] =
        "23\n234\n45\n12\n123\n12345\n0\n39\n23\n{ 7; 2; 3; 9; 5 }\n239\n»al«\n4\n2\n3\n";
    const SPF_sicherheits_modus_e modi[] = { SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL };
    for (g32 i = 0; i < 2; ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen_mit_modus(schöpfer, "teilsicht.sss", quelle, 0, modi[i]);
        TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Teilsichten müssen übersetzen");
        TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Teilsichten müssen laufen");
        if (!bis_text_ist_gleich(e.ausgabe_text, bis_text((char*)erwartet)))
        {
            fprintf(stderr, "Teilsichten, Ausgabe:\n%.*s\n", (int)e.ausgabe_text.größe, e.ausgabe_text.daten);
        }
        TEST_ANNAHME(bis_text_ist_gleich(e.ausgabe_text, bis_text((char*)erwartet)), "Werte der Teilsichten");
    }

    // Außerhalb der Grenzen: Panik im geprüften Modus
#define QS_TEIL "Ausführen || () -> G32 { b | [4]G32. i | G32 = -1. n | N64 = 5. t | Text = »abc«. "
    static const char* const daneben[] = {
        QS_TEIL "s |= b[0..n]. ergo 0. }",
        QS_TEIL "s |= b[n..]. ergo 0. }",
        QS_TEIL "s |= b[i..2]. ergo 0. }",
        QS_TEIL "s |= b[0..i]. ergo 0. }",
        QS_TEIL "s |= b[0..=4]. ergo 0. }",
        QS_TEIL "s |= b[0..=i]. ergo 0. }",
        QS_TEIL "s |= b[3..1]. ergo 0. }",
        QS_TEIL "s |= t[2..n]. ergo 0. }",
        QS_TEIL "p | [*]G32 = b/daten. s |= p[2..1]. ergo 0. }",
        QS_TEIL "s | []G32 = b[1..2]. u |= s[..2]. ergo 0. }",
    };
    for (size_t i = 0; i < sizeof(daneben) / sizeof(daneben[0]); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "teilsicht_grenze.sss", daneben[i], 0);
        TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Fall außerhalb der Grenzen muss übersetzen");
        TEST_ANNAHME(!e.vm_ergebnis.erfolgreich && strstr(e.vm_ergebnis.fehler_text.daten, "Teilsicht außerhalb") != NULL,
            "Teilsicht außerhalb der Grenzen muss anhalten");
    }

    static const char* const meldungen[][2] = {
        { QS_TEIL "p | [*]G32 = b/daten. s |= p[1..]. ergo 0. }", "braucht ein Ende" },
        { QS_TEIL "s |= n[1..2]. ergo 0. }", "gibt es nur auf Feldern" },
        { QS_TEIL "z | *[4]G32 = &b. s |= z[1..2]. ergo 0. }", "gibt es nur auf Feldern" },
        { QS_TEIL "s |= b[(1..2)]. ergo 0. }", "ohne Klammern" },
        { QS_TEIL "b[1..2] = b[0..1]. ergo 0. }", "nichts zuweisen" },
        { QS_TEIL "s |= &b[1..2]. ergo 0. }", "ohne Adresse" },
        { QS_TEIL "s |= b[1,5..2]. ergo 0. }", "Arithmetischen Operanden" },
        { QS_TEIL "s |= b[1..=]. ergo 0. }", "Ausdruck erwartet" },
        { QS_TEIL "s | [2]G32 = b[1..3]. ergo 0. }", "nicht kompatibel" },
        { "K[T] || schablone { x | T. }\nAusführen || () -> G32 { k |= K[1..]. ergo 0. }", "kein Typargument" },
    };
#undef QS_TEIL
    for (size_t i = 0; i < sizeof(meldungen) / sizeof(meldungen[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(schöpfer->bs, meldungen[i][0], meldungen[i][1]), "Diagnose fehlt oder ist falsch");
    }
    return prüfung_ergebnis_erfolg();
}

// Hinter Sicht, Feld, Zeiger und Routinenwert wird nichts umgewandelt (sss-a6ju)
static Prüfung_Ergebnis
ir_vm_prüfer_gleiche_darstellung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
#define QS_DAR "P || schablone { x | G32. y | G32. }\nF || (x | G32) -> G32 { ergo x. }\n" \
        "Ausführen || () -> G32 { a | [4]G32 = { 1; 2; 3; 4 }. i | G32 = 7. b | [4]N8. "
    static const char* const verboten[] = {
        QS_DAR "s | []G32 = a. t | []D32 = s. ergo 0. }",
        QS_DAR "s | []D32 = a. ergo 0. }",
        QS_DAR "s | [4]D32 = a. ergo 0. }",
        QS_DAR "s | []G64 = a. ergo 0. }",
        QS_DAR "s | []G16 = b. ergo 0. }",
        QS_DAR "s | []D32 = a[1..3]. ergo 0. }",
        QS_DAR "p | *D32 = &i. ergo 0. }",
        QS_DAR "p | *G64 = &i. ergo 0. }",
        QS_DAR "p | [*]D32 = a/daten. ergo 0. }",
        QS_DAR "p | *[]G32 = &a. ergo 0. }",
        QS_DAR "s | [2][4]G32. t | [][]G32 = s. ergo 0. }",
        QS_DAR "f | (G64) -> G32 = F. ergo 0. }",
        QS_DAR "f | (G32) -> G64 = F. ergo 0. }",
        QS_DAR "q |= { /y = 1 }. p | *P = &q. ergo 0. }",
    };
    for (size_t i = 0; i < sizeof(verboten) / sizeof(verboten[0]); ++i)
    {
        if (!qs_fremd_meldet(schöpfer->bs, verboten[i], "nicht kompatibel"))
        {
            fprintf(stderr, "Umdeutung nicht gemeldet: %s\n", verboten[i]);
            TEST_ANNAHME(false, "Verschiedene Elementtypen müssen unverträglich sein");
        }
    }

    // Werte werden weiter umgewandelt, `*Einheit` passt zu jedem Zeiger
    static const char* const erlaubt[] = {
        QS_DAR "s | []G32 = a. t | []G32 = s[1..]. d | D32 = a[0]. ergo t[0] - 2. }",
        QS_DAR "s | [3]D32 = { 1; 2; 3 }. t | []D32 = s. ergo 0. }",
        QS_DAR "s | [2][2]G64 = { { 1; 2 }; { 3; 4 } }. t | [][2]G64 = s. ergo 0. }",
        QS_DAR "p | *Einheit = &i. q | *G32 = p. ergo *q - 7. }",
        QS_DAR "z | [1]*G32 = { &i }. s | []*Einheit = z. ergo 0. }",
        QS_DAR "f | (G32) -> G32 = F. ergo f(0). }",
        QS_DAR "q | P = { /x = 1; /y = 2 }. p | *P = &q. s | [1]*P = { &q }. t | []*P = s. ergo p/x - 1. }",
    };
#undef QS_DAR
    for (size_t i = 0; i < sizeof(erlaubt) / sizeof(erlaubt[0]); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "gleiche_darstellung.sss", erlaubt[i], 0);
        if (!e.kompilierung_ok)
        {
            fprintf(stderr, "Fälschlich abgelehnt: %s\n", erlaubt[i]);
        }
        TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Gleiche Darstellung muss übersetzen");
        TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Gleiche Darstellung muss laufen");
    }
    return prüfung_ergebnis_erfolg();
}

// Ein Bereich steht nur in »für«, in Mustern und als Teilsicht (sss-vdso)
static Prüfung_Ergebnis
ir_vm_prüfer_bereich_als_wert_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    static const char* const verboten[] = {
        "Ausführen || () -> G32 { s |= (1..2). ergo 0. }",
        "Ausführen || () -> G32 { s |= 1..2. ergo 0. }",
        "Ausführen || () -> G32 { s | G32 = 1..=2. ergo 0. }",
        "Ausführen || () -> G32 { s | G32 = 0. s = (1..2). ergo 0. }",
        "Ausführen || () -> G32 { ergo 1..2. }",
        "Ausführen || () -> G32 { (1..2). ergo 0. }",
        "Ausführen || () -> G32 { s |= (1..2) + 3. ergo 0. }",
        "Ausführen || () -> G32 { s | [2]G32 = { 1..2; 3 }. ergo 0. }",
        "Ausführen || () -> G32 { #ausgabe 1..3\n ergo 0. }",
        "Ausführen || () -> G32 { s |= #! (1..2). ergo 0. }",
        "Ausführen || () -> G32 { für i | (0..1)..3 { } ergo 0. }",
        "F || (x | G32) -> G32 { ergo x. }\nAusführen || () -> G32 { ergo F((1..2)). }",
        "K || 1..2.\nAusführen || () -> G32 { ergo 0. }",
        "S || schablone { x | G32 = 1..2. }\nAusführen || () -> G32 { ergo 0. }",
    };
    for (size_t i = 0; i < sizeof(verboten) / sizeof(verboten[0]); ++i)
    {
        if (!qs_fremd_meldet(schöpfer->bs, verboten[i], "Ein Bereich a..b ist kein Wert"))
        {
            fprintf(stderr, "Bereich als Wert nicht gemeldet: %s\n", verboten[i]);
            TEST_ANNAHME(false, "Ein Bereich als Wert muss abgelehnt werden");
        }
    }

    static const char gültig[] =
        "Ausführen || () -> G32\n"
        "{\n"
        "    b | [4]G32 = { 1; 2; 3; 4 }. n | N8 = 2. s | G32 = 0.\n"
        "    für i | ((1..3)) { s += i. }\n"
        "    für i | 0..n { s += G32(i) * 10. }\n"
        "    für w | b[1..3] { s += w * 100. }\n"
        "    weiche s { 0..500 => { s = -1. } 510..=520 => { s += 1000. } sonst => { s = -2. } }\n"
        "    #ausgabe s\n"
        "    ergo 0.\n"
        "}\n";
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "bereich.sss", gültig, 0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Bereiche in für, Muster und Teilsicht müssen übersetzen");
    TEST_ANNAHME(bis_text_ist_gleich(e.ausgabe_text, bis_text("1513\n")), "Wert mit Bereichen in für, Muster und Teilsicht");
    return prüfung_ergebnis_erfolg();
}

IR_VM_Prüfer
ir_vm_prüfer(void)
{
    IR_VM_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

static void
ir_vm_prüfer_ausführen(
    SPF_schöpfer_t* schöpfer,
    IR_VM_Prüfer* prüfer,
    BIS_text_t name,
    IR_VM_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
ir_vm_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer, FILE* ausgabe)
{
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("IR Verifier gültig & Fehlererkennung"), ir_vm_prüfer_verifier_gültig_und_fehler_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("IR-Ausgabe (--ir)"), ir_vm_prüfer_ausgabe_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Arithmetik, Dezimalzahlen & Zuweisungsops"), ir_vm_prüfer_arithmetik_und_dezimal_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Short-Circuit Logik (∧, ∨, ¬)"), ir_vm_prüfer_short_circuit_logik_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Kontrollfluss, Für, Solange & Weiche"), ir_vm_prüfer_kontrollfluss_und_weiche_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E für über Feld, Sicht, Bereich und »es«"), ir_vm_prüfer_für_über_sammlungen_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("Teilsichten b[a..c] auf Feld, Sicht, Zeiger und Text"), ir_vm_prüfer_teilsicht_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("Gleiche Darstellung hinter Sicht, Feld, Zeiger und Routinenwert"), ir_vm_prüfer_gleiche_darstellung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("Ein Bereich ist kein Wert"), ir_vm_prüfer_bereich_als_wert_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Rekursion (Fakultät & Fibonacci)"), ir_vm_prüfer_rekursion_fakultät_und_fibonacci_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Schablonen, Komposita & Mutation"), ir_vm_prüfer_schablonen_kompositum_und_mutation_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Felder, Index & Zeiger (& / *)"), ir_vm_prüfer_felder_und_zeiger_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E final (Defer) LIFO-Ausführung"), ir_vm_prüfer_final_defer_lifo_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Modulübergreifender Funktionsaufruf"), ir_vm_prüfer_modul_übergreifend_ausführen_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Compile-Time Execution (#!) & Fuel"), ir_vm_prüfer_comptime_ausführen_und_fuel_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E #! rechnet nur nötige Anfangswerte aus"), ir_vm_prüfer_comptime_anfangswerte_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E #! ohne Ergebnis läuft nur beim Erstellen"), ir_vm_prüfer_comptime_ohne_ergebnis_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E #! mit Ergebnis in Modulen und Ausprägungen"), ir_vm_prüfer_comptime_module_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Aufruf ohne Ergebnis als Argument"), ir_vm_prüfer_einheit_als_argument_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E VM Laufzeit-Sicherheit (Div0 & Fuel)"), ir_vm_prüfer_laufzeit_sicherheit_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E REPL Sitzung, Befehle & Fehler-Reset"), ir_vm_prüfer_repl_sitzung_und_fehler_reset_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("REPL: Fasern in mehreren Eingaben"), ir_vm_prüfer_repl_fasern_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("REPL: ein Faden für alle Eingaben"), ir_vm_prüfer_repl_ein_faden_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E REPL Zustand bleibt, Altes läuft nicht noch einmal"), ir_vm_prüfer_repl_zustand_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E REPL: Module bleiben zwischen Eingaben analysiert"), ir_vm_prüfer_repl_vorspann_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Variante Tagged Union, weiche-Ausdruck, wert & @Escape"), ir_vm_prüfer_variante_tagged_union_und_weiche_ausdruck_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E weiche Bereiche, Text, Schablone, OR-Binding & wenn/solange"), ir_vm_prüfer_weiche_bereiche_text_schablone_und_kurzformen_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Mehrfach-Rückgabe in Registern, Bindung & * Verwerfen"), ir_vm_prüfer_mehrfach_rückgabe_register_und_bindung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Benamte Rückgabe, Zero-Init, oder_ergo & final"), ir_vm_prüfer_benamte_rückgabe_und_oder_ergo_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Standardwerte von Rückgaben"), ir_vm_prüfer_rückgabe_standards_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Anfangswert einer Variante und Zuweisung vor dem Lesen"), ir_vm_prüfer_anfangswert_variante_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Typ des Zählers eines Bereichs"), ir_vm_prüfer_bereich_typ_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E impl, vertrag, Default-Methoden, UFCS, Operatoren & *dyn"), ir_vm_prüfer_impl_vertrag_und_dyn_dispatch_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Generics, Monomorphisierung, Const-Generics & typ-Aliase"), ir_vm_prüfer_generiks_monomorph_und_typ_alias_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Speichersicherheit, Umbruch-Arithmetik & Modi"), ir_vm_prüfer_speicher_sicherheit_und_modi_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Umgebung, #umgebung & mit umgebung LIFO"), ir_vm_prüfer_umgebung_und_mit_umgebung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Schleifen belegen Stapelspeicher nur einmal"), ir_vm_prüfer_schleifen_speicher_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Hauptfaden hat so viel Platz wie nativ"), ir_vm_prüfer_hauptfaden_speicher_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Feldstandards"), ir_vm_prüfer_feldstandards_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Speicherwirt (Arena/Prüf) & Gepufferte E/A"), ir_vm_prüfer_speicherwirt_und_ea_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E mit: Felder, Methoden, Konstanten, Parameter & Module"), ir_vm_prüfer_mit_felder_methoden_parameter_und_module_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E mit: Konflikte, Auswahl, Dateiebene & Parameter"), ir_vm_prüfer_mit_fehlerfälle_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E mit-Einbettung: Zugriff, Methoden, Zeigerumwandlung & Initialisierung"), ir_vm_prüfer_einbettung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E mit-Einbettung: Dopplungen, Werte & Verträge"), ir_vm_prüfer_einbettung_fehlerfälle_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Text: /länge, /daten & leerer Standardtext"), ir_vm_prüfer_text_bytes_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Variable Argumentzahl: ..T, ..folge & *dyn Verpackung"), ir_vm_prüfer_variadisch_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Textformatierung: Platzhalter, Verträge, Lokalisierung & Prüfung"), ir_vm_prüfer_formatierung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Zahlliterale: 64 Bit, D64 & Bereichsprüfung"), ir_vm_prüfer_zahlliterale_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Literale und Konstanten rechnen im Typ der Umgebung"), ir_vm_prüfer_literaltyp_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E N128/G128: Rechnen, Aufrufe, Überlauf & Formatierung"), ir_vm_prüfer_128_bit_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E #ausgabe: alle Typen, Struktur, Zyklen & Lokalisierungsfreiheit"), ir_vm_prüfer_debug_ausgabe_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E H1: Speicher-Intrinsics (Kopieren, Verschieben, Setzen, Vergleichen)"), ir_vm_prüfer_h1_speicher_intrinsics_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E H2: MitIndex[S] Lesen, Schreiben, Feldmutation & &c[i]"), ir_vm_prüfer_h2_mit_index_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E H3: Iterator & MitIteration in für-Schleifen"), ir_vm_prüfer_h3_iterator_für_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E H5: oder_ergo mit Aus[Q], Option[T] & Ausdrücken"), ir_vm_prüfer_h5_oder_ergo_erweitert_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Stufe 1: std/kern.sss, Haldenwirt & typisierte Allokation"), ir_vm_prüfer_stdlib_stufe1_kern_speicher_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E mit-Block (MitRahmen): Option, LIFO, Ausstiege, Generik, *dyn & #!"), ir_vm_prüfer_mit_block_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E mit-Block (MitRahmen): Diagnosen & Fehlerfälle"), ir_vm_prüfer_mit_block_fehlerfälle_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Vereinigungen: Layout, Bit-Uminterpretation, mit-Einbettung, Generik, #!, #ausgabe & Selbst"), ir_vm_prüfer_vereinigung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Vereinigungen: Diagnosen & Fehlerfälle"), ir_vm_prüfer_vereinigung_fehlerfälle_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Typkonstanten: Zahltypen, Aliase, #wenn, weiche, impl & Verträge"), ir_vm_prüfer_typkonstanten_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Globale Variablen: Kreise über Routinen"), ir_vm_prüfer_globale_kreise_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("E2E Variante ohne Nutzdaten -> Ganzzahl (N64, N8, G64 & Konstanten)"), ir_vm_prüfer_variante_ganzzahl_umwandlung_prüfen, ausgabe);
    ir_vm_prüfer_ausführen(schöpfer, prüfer, bis_text("JIT der VM: gleiche Ergebnisse, Fehler und Schrittzahlen wie interpretiert"), ir_vm_prüfer_jit_prüfen, ausgabe);
}

Prüfung_Ergebnis
ir_vm_prüfer_verifier_gültig_und_fehler_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t* sp = schöpfer->pspeicher;

    // 1. Gueltige Routine
    SPF_ir_modul_t* m1 = spf_ir_modul_erstellen(sp);
    spf_ir_modul_init(sp, m1);
    SPF_ir_routine_t* r1 = spf_ir_routine_hinzufügen(sp, m1, bis_text("Ok"), SPF_IR_TYP_G32);
    SPF_ir_block_t* b1 = spf_ir_block_hinzufügen(sp, r1, bis_text("einstieg"));
    g32 v0 = spf_ir_wert_neu(sp, r1, SPF_IR_TYP_G32);
    spf_ir_anweisung_anfügen(sp, r1, b1->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_KONST_GANZ, .typ = SPF_IR_TYP_G32, .ziel = v0,
        .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG, .ganz_wert = 42
    });
    spf_ir_anweisung_anfügen(sp, r1, b1->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_RÜCKGABE, .typ = SPF_IR_TYP_EINHEIT, .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = v0, .op2 = SPF_IR_WERT_UNGÜLTIG
    });
    SPF_diagnostik_t* d1 = spf_diagnostik(sp);
    TEST_ANNAHME_GL_G32(1, spf_ir_modul_prüfen(sp, m1, d1), "Gültiges IR-Modul muss Verifier bestehen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(d1->meldungen), "Gültiges Modul darf keine Verifier-Fehler melden");

    // 2. Fehlerhaftes Modul: fehlender Terminator + ungueltiges Sprungziel
    SPF_ir_modul_t* m2 = spf_ir_modul_erstellen(sp);
    spf_ir_modul_init(sp, m2);
    SPF_ir_routine_t* r2 = spf_ir_routine_hinzufügen(sp, m2, bis_text("Kaputt"), SPF_IR_TYP_EINHEIT);
    SPF_ir_block_t* b2 = spf_ir_block_hinzufügen(sp, r2, bis_text("einstieg"));
    spf_ir_anweisung_anfügen(sp, r2, b2->id, (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_SPRUNG, .typ = SPF_IR_TYP_EINHEIT, .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG, .block_dann = 99
    });
    SPF_diagnostik_t* d2 = spf_diagnostik(sp);
    TEST_ANNAHME_GL_G32(0, spf_ir_modul_prüfen(sp, m2, d2), "Ungültiges Sprungziel muss vom Verifier abgelehnt werden");
    TEST_ANNAHME(bis_feld_anzahl(d2->meldungen) >= 1, "Verifier muss Fehlermeldung schreiben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_arithmetik_und_dezimal_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e1 = qs_e2e_ausführen(schöpfer, "arith.sss",
        "Ausführen || () -> G32 {\n"
        "    x | G32 = (2 + 3) * 4 - 6 : 2.\n"
        "    x += 5.\n"
        "    x -= 2.\n"
        "    x *= 3.\n"
        "    x := 5.\n"
        "    r | G32 = x % 7.\n"
        "    ergo x * 10 + r.\n"
        "}\n",
        0);
    // (2+3)*4 - 3 = 17; +5=22; -2=20; *3=60; :5=12; r=12%7=5 -> 125
    TEST_ANNAHME_GL_G32(1, e1.kompilierung_ok, "Arithmetik-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e1.vm_ergebnis.erfolgreich, "Arithmetik-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(125, (g32)e1.vm_ergebnis.rückgabe_ganz, "Falsches Arithmetik-Ergebnis");

    QS_e2e_ergebnis_t e2 = qs_e2e_ausführen(schöpfer, "dezimal.sss",
        "Ausführen || () -> D64 {\n"
        "    a | D64 = 1,5.\n"
        "    b | D64 = 2,25.\n"
        "    c | D64 = (a + b) * 2,0.\n"
        "    wenn c > 7,0 {\n"
        "        ergo c.\n"
        "    }\n"
        "    ergo 0,0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e2.kompilierung_ok, "Dezimal-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e2.vm_ergebnis.erfolgreich, "Dezimal-Ausführung fehlgeschlagen");
    TEST_ANNAHME(fabs(e2.vm_ergebnis.rückgabe_dezimal - 7.5) < 0.0001, "Falsches Dezimal-Ergebnis (erwartet 7.5)");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_short_circuit_logik_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // Wenn Short-Circuit nicht funktionieren wuerde, wuerde (1 : 0) einen VM-Divisionsfehler ausloesen!
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "logik.sss",
        "Ausführen || () -> G32 {\n"
        "    a | Bool = unwahr ∧ (1 : 0 == 0).\n"
        "    b | Bool = wahr ∨ (1 : 0 == 0).\n"
        "    c | Bool = ¬a ∧ b.\n"
        "    wenn c {\n"
        "        ergo 1.\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Logik-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Short-Circuit fehlgeschlagen (rechte Seite wurde ausgewertet!)");
    TEST_ANNAHME_GL_G32(1, (g32)e.vm_ergebnis.rückgabe_ganz, "Logik-Ergebnis muss 1 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_kontrollfluss_und_weiche_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "fluss.sss",
        "Farbe || variante { Rot. Grün. Blau. }\n"
        "Ausführen || () -> G32 {\n"
        "    summe | G32 = 0.\n"
        "    für i | 1..=10 {\n"
        "        wenn i == 5 { weiter. }\n"
        "        wenn i == 9 { raus. }\n"
        "        summe += i.\n"
        "    }\n"
        "    k | G32 = 0.\n"
        "    solange k < 3 {\n"
        "        k += 1.\n"
        "        summe += 10.\n"
        "    }\n"
        "    f | Farbe = Farbe/Grün.\n"
        "    weiche f {\n"
        "        Farbe/Rot => summe += 100.\n"
        "        Farbe/Grün => summe += 200.\n"
        "        Farbe/Blau => summe += 300.\n"
        "    }\n"
        "    ergo summe.\n"
        "}\n",
        0);
    // 1+2+3+4+6+7+8 = 31; +30 = 61; +200 = 261
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Kontrollfluss-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Kontrollfluss-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(261, (g32)e.vm_ergebnis.rückgabe_ganz, "Kontrollfluss/Weiche Ergebnis muss 261 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_rekursion_fakultät_und_fibonacci_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "rekursion.sss",
        "Ausführen || () -> G32 {\n"
        "    f | G32 = Fakultät(6).\n"
        "    g | G32 = Fib(10).\n"
        "    ergo f + g.\n"
        "}\n"
        "Fakultät || (n | G32) -> G32 {\n"
        "    wenn n <= 1 { ergo 1. }\n"
        "    ergo n * Fakultät(n - 1).\n"
        "}\n"
        "Fib || (n | G32) -> G32 {\n"
        "    wenn n <= 1 { ergo n. }\n"
        "    ergo Fib(n - 1) + Fib(n - 2).\n"
        "}\n",
        0);
    // 6! = 720, Fib(10) = 55 -> 775
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Rekursion-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Rekursion-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(775, (g32)e.vm_ergebnis.rückgabe_ganz, "720 + 55 muss 775 ergeben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_schablonen_kompositum_und_mutation_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "schablone.sss",
        "Punkt || schablone {\n"
        "    x | G8.\n"
        "    y | G64.\n"
        "    z | G32.\n"
        "}\n"
        "Ausführen || () -> G64 {\n"
        "    p | Punkt = { /x = 5; /y = 100; /z = 20 }.\n"
        "    p/z += 7.\n"
        "    q | Punkt = p.\n"
        "    q/x = 10.\n"
        "    ergo p/x + q/x + q/z + p/y.\n"
        "}\n",
        0);
    // p/x=5 (unveraendert durch Kopie q!), q/x=10, q/z=27, p/y=100 -> 142
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Schablone-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Schablone-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(142, (g32)e.vm_ergebnis.rückgabe_ganz, "Schablonen-Kopie & Alignment Ergebnis muss 142 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_felder_und_zeiger_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "felder.sss",
        "Ausführen || () -> G32 {\n"
        "    a | [5]G32.\n"
        "    für i | 0..5 {\n"
        "        a[i] = (i + 1) * 10.\n"
        "    }\n"
        "    summe | G32 = 0.\n"
        "    für i | 0..5 {\n"
        "        summe += a[i].\n"
        "    }\n"
        "    z | *G32 = &summe.\n"
        "    *z = *z + 5.\n"
        "    ergo summe.\n"
        "}\n",
        0);
    // 10+20+30+40+50 = 150, +5 via Zeiger = 155
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Felder/Zeiger-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Felder/Zeiger-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(155, (g32)e.vm_ergebnis.rückgabe_ganz, "Felder/Zeiger Ergebnis muss 155 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_final_defer_lifo_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "final.sss",
        "Ausführen || () -> G32 {\n"
        "    final #ausgabe »eins«\n"
        "    final #ausgabe »zwei«\n"
        "    #ausgabe »rumpf«\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "final-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "final-Ausführung fehlgeschlagen");
    TEST_ANNAHME(bis_text_ist_gleich(e.ausgabe_text, bis_text("»rumpf«\n»zwei«\n»eins«\n")),
        "final muss in LIFO-Reihenfolge vor ergo laufen (erwartet: »rumpf«, »zwei«, »eins«)");

    return prüfung_ergebnis_erfolg();
}

static w32
qs_e2e_modul_vfs_lesen(BIS_text_t dateiname, BIS_datei_t* erg)
{
    if (bis_text_ist_gleich(dateiname, bis_text("e2e/mathe.sss")))
    {
        erg->name = dateiname;
        erg->inhalt = bis_text("Quadrat || (n | G32) -> G32 { ergo n * n. }\n");
        erg->größe = erg->inhalt.größe;
        return true;
    }
    if (bis_text_ist_gleich(dateiname, bis_text("e2e/werte.sss")))
    {
        erg->name = dateiname;
        erg->inhalt = bis_text(
            "Paar || schablone { a | G32. b | G32. }\n"
            "grund | G32 = 100.\n"
            "Dreifach || (n | G32) -> G32 { ergo n * 3. }\n");
        erg->größe = erg->inhalt.größe;
        return true;
    }
    if (bis_text_ist_gleich(dateiname, bis_text("e2e/farben.sss")))
    {
        erg->name = dateiname;
        erg->inhalt = bis_text(
            "Farbe || variante { Rot. Grün. }\nimpl Farbe { STD | G32 = 42. }\n"
            "mit Farbe.\nHeim || () -> Farbe { ergo Grün. }\n");
        erg->größe = erg->inhalt.größe;
        return true;
    }
    if (bis_text_ist_gleich(dateiname, bis_text("e2e/weiter.sss")))
    {
        erg->name = dateiname;
        erg->inhalt = bis_text("W || #import »werte.sss«.\nmit W.\nVier || () -> G32 { ergo Dreifach(1) + 1. }\n");
        erg->größe = erg->inhalt.größe;
        return true;
    }
    return false;
}

Prüfung_Ergebnis
ir_vm_prüfer_modul_übergreifend_ausführen_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiEinlesen = qs_e2e_modul_vfs_lesen;
    SPF_schöpfer_t lokal = spf_schöpfer(schöpfer->pspeicher, schöpfer->pspeicher, bs);

    QS_e2e_ergebnis_t e = qs_e2e_ausführen(&lokal, "e2e/app.sss",
        "M || #import »mathe.sss«.\n"
        "Ausführen || () -> G32 {\n"
        "    ergo M/Quadrat(7).\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Modul-E2E-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Modul-E2E-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(49, (g32)e.vm_ergebnis.rückgabe_ganz, "M/Quadrat(7) muss 49 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_comptime_ausführen_und_fuel_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. #! Fakultät(5) wird zur Compile-Zeit zu Konstante 120 gefaltet!
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "comptime.sss",
        "Fakultät || (n | G32) -> G32 {\n"
        "    wenn n <= 1 { ergo 1. }\n"
        "    ergo n * Fakultät(n - 1).\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    v | G32 = #! Fakultät(5).\n"
        "    ergo v + 3.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Comptime-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Comptime-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(123, (g32)e.vm_ergebnis.rückgabe_ganz, "#! Fakultät(5) + 3 muss 123 ergeben");

    // Verifiziere dass in Ausführen KEIN AUFRUF mehr vorkommt (echte Compile-Time-Faltung!)
    SPF_ir_routine_t* haupt = spf_ir_routine_suchen(e.ir_modul, bis_text("Ausführen"));
    TEST_ANNAHME_IST_NICHT_NULL(haupt, "Hauptroutine im IR fehlt");
    w32 hat_aufruf = false;
    w32 hat_konst_120 = false;
    for (n64 bi = 0; bi < bis_sf_anzahl(&haupt->blöcke); ++bi)
    {
        SPF_ir_block_t* blk = bis_sf_element(&haupt->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&blk->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* anw = bis_sf_element(&blk->anweisungen, ai);
            if (anw->op == SPF_IR_OP_AUFRUF) hat_aufruf = true;
            if (anw->op == SPF_IR_OP_KONST_GANZ && anw->ganz_wert == 120) hat_konst_120 = true;
        }
    }
    TEST_ANNAHME_GL_G32(0, hat_aufruf, "#! Fakultät(5) darf zur Laufzeit keinen Aufruf mehr enthalten");
    TEST_ANNAHME_GL_G32(1, hat_konst_120, "#! Fakultät(5) muss als Konstante 120 in der IR stehen");

    // 2. Endlosschleife in #! wird durch Fuel-Limit sauber abgebrochen (kein Haenger!)
    QS_e2e_ergebnis_t e_endlos = qs_e2e_ausführen(schöpfer, "comptime_fuel.sss",
        "Endlos || () -> G32 {\n"
        "    solange wahr { }\n"
        "    ergo 0.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    x | G32 = #! Endlos().\n"
        "    ergo x.\n"
        "}\n",
        500);
    TEST_ANNAHME_GL_G32(0, e_endlos.kompilierung_ok, "Endlosschleife in #! muss per Fuel-Limit abgebrochen werden");
    TEST_ANNAHME(e_endlos.diagnose_anzahl >= 1, "Fuel-Überschreitung in #! muss Diagnose melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_comptime_anfangswerte_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
#define LAUF "Lauf || (n | G32) -> G32 { #ausgabe n. ergo n. }\n"
    // Die Ausgabe enthält erst, was `#!` schreibt, dann das Programm
    static const struct { const char* quelle; const char* ausgabe; } fälle[] = {
        // Der eigene Anfangswert läuft einmal
        { LAUF "b | G32 = #! Lauf(7).\nAusführen || () { }\n", "7\n" },
        // Andere Anfangswerte nur, wenn sie gebraucht werden: `a` für das erste, für das zweite nichts
        { LAUF "a | G32 = Lauf(1).\nAusführen || () { x |= #! Lauf(a + 1). y |= #! Lauf(5). }\n", "1\n2\n5\n1\n" },
        // Das gebrauchte `#!` kommt zuerst, auch über Routinen und in Mehrfachbindungen
        { LAUF "a | G32 = #! Lauf(b + 1).\nb | G32 = #! Lauf(1).\nAusführen || () { #ausgabe a. }\n", "1\n2\n2\n" },
        { LAUF "F || () -> G32 { ergo #! Lauf(4). }\ny | G32 = F().\nz | G32 = #! F() + y.\n"
          "Ausführen || () { #ausgabe z. }\n", "4\n8\n" },
        { LAUF "Zwei || (n | G32) -> (G32; G32) { #ausgabe n. ergo n; n + 1. }\na; b |= Zwei(3).\n"
          "c | G32 = #! Lauf(b).\nd |= #! Lauf(#! Lauf(8) + 1).\nAusführen || () { #ausgabe c + d. }\n",
          "3\n4\n8\n9\n3\n13\n" },
        // `#umgebung`-Standardwerte
        { LAUF "#umgebung tiefe | G32 = #! Lauf(6).\nAusführen || () { #ausgabe #! Lauf(umgebung/tiefe + 1). }\n",
          "6\n7\n7\n" },
        // Wer eine gebrauchte Variable verändert, gehört dazu, auch über eine abgelegte Adresse
        { "t | [3]G32.\nFülle || () -> Bool { t[1] = 9. ergo wahr. }\nok | Bool = Fülle().\n"
          "Ausführen || () { #ausgabe #! t[1]. }\n", "9\n" },
        { "x | G32 = 3.\np | *G32 = &x.\nSchreibe || () -> Bool { *p = 77. ergo wahr. }\nok | Bool = Schreibe().\n"
          "Ausführen || () { #ausgabe #! x + 1. }\n", "78\n" },
    };
#undef LAUF
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "comptime_anfangswerte.sss", fälle[i].quelle, 0);
        TEST_ANNAHME(e.kompilierung_ok && e.vm_ergebnis.erfolgreich, (char*)fälle[i].quelle);
        if (!bis_text_ist_gleich(e.ausgabe_text, bis_text((char*)fälle[i].ausgabe)))
        {
            fprintf(stderr, "\n  Fall %d: »%.*s«\n", (int)i, (int)e.ausgabe_text.größe, e.ausgabe_text.daten);
            TEST_ANNAHME(false, (char*)fälle[i].quelle);
        }
    }

    // Ein `#!`, das seine eigene Variable liest, auch über eine zweite
    QS_e2e_ergebnis_t kreis = qs_e2e_ausführen(schöpfer, "comptime_kreis.sss",
        "L || () -> G32 { ergo b + 1. }\nb | G32 = #! L().\nAusführen || () { #ausgabe b. }\n", 0);
    TEST_ANNAHME(!kreis.kompilierung_ok && kreis.diagnose_anzahl == 1, "Kreis über #! muss ein Fehler sein");
    kreis = qs_e2e_ausführen(schöpfer, "comptime_kreis2.sss",
        "F || () -> G32 { ergo b + 1. }\nG || () -> G32 { ergo a + 1. }\na | G32 = #! F().\nb | G32 = #! G().\n"
        "Ausführen || () { #ausgabe a. }\n", 0);
    TEST_ANNAHME(!kreis.kompilierung_ok, "Kreis über zwei #! muss ein Fehler sein");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_laufzeit_sicherheit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Division durch Null -> sauberer Laufzeitfehler statt SIGFPE
    QS_e2e_ergebnis_t e1 = qs_e2e_ausführen(schöpfer, "div0.sss",
        "Ausführen || () -> G32 {\n"
        "    a | G32 = 10.\n"
        "    b | G32 = 0.\n"
        "    ergo a : b.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e1.kompilierung_ok, "Div0-Programm muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e1.vm_ergebnis.erfolgreich, "Division durch 0 muss Laufzeitfehler liefern");

    // 2. Endlosschleife mit Fuel-Limit
    QS_e2e_ergebnis_t e2 = qs_e2e_ausführen(schöpfer, "fuel.sss",
        "Ausführen || () -> G32 {\n"
        "    solange wahr { }\n"
        "    ergo 0.\n"
        "}\n",
        1000);
    TEST_ANNAHME_GL_G32(1, e2.kompilierung_ok, "Fuel-Programm muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e2.vm_ergebnis.erfolgreich, "Endlosschleife muss durch Fuel abgebrochen werden");
    TEST_ANNAHME(e2.vm_ergebnis.schritte_ausgeführt >= 1000, "Schrittzähler muss Fuel-Limit erreicht haben");

    // 3. Feld hinter einem Nullzeiger: Laufzeitfehler, nicht der reservierte Speicheranfang
    QS_e2e_ergebnis_t e3 = qs_e2e_ausführen(schöpfer, "null_feld.sss",
        "S || schablone { a | G64. b | G64. }\n"
        "Ausführen || () -> G32 {\n"
        "    z | *S = undefiniert.\n"
        "    x |= z/b.\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e3.kompilierung_ok, "Nullfeld-Programm muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e3.vm_ergebnis.erfolgreich, "Zugriff über den Nullzeiger muss scheitern");

    return prüfung_ergebnis_erfolg();
}

typedef struct
{
    const char* zeile;
    const char* ausgabe; // NULL: die Zeile muss scheitern
} QS_repl_schritt_t;

// Führt die Zeilen nacheinander aus; liefert die erste, die etwas anderes tut als erwartet, sonst NULL
static const char*
qs_repl_schritte(BIS_speicher_t* sp, SPF_repl_t* repl, const QS_repl_schritt_t* schritte, size_t anzahl)
{
    SPF_ausgabe_puffer_t puf = {0};
    bis_sf_init(&puf);
    for (size_t i = 0; i < anzahl; ++i)
    {
        bis_sf_leeren(&puf);
        SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)schritte[i].zeile), NULL, &puf);
        size_t länge = (size_t)bis_sf_anzahl(&puf);
        char* text = (char*)sp->Anfordern(sp, (g64)länge + 1);
        for (size_t k = 0; k < länge; ++k)
        {
            text[k] = bis_sf_wert(&puf, k);
        }
        text[länge] = '\0';
        if (erg.erfolgreich != (schritte[i].ausgabe != NULL) ||
            (schritte[i].ausgabe != NULL && strcmp(text, schritte[i].ausgabe) != 0))
        {
            fprintf(stderr, "REPL: »%s« ergibt »%s«\n", schritte[i].zeile, text);
            return schritte[i].zeile;
        }
    }
    return NULL;
}

Prüfung_Ergebnis
ir_vm_prüfer_repl_zustand_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &flüchtig, bs, repl);

    static const QS_repl_schritt_t schritte[] = {
        // Nebenwirkungen kommen genau einmal
        { "Lauf || () -> G32 { #ausgabe »lief«. ergo 7. }", "" },
        { "a | G32 = Lauf()", "»lief«\n" },
        { "a", "7\n" },
        { "Lauf()", "»lief«\n7\n" },
        { "a + 1", "8\n" },
        { "a += 10", "" },
        { "a += 10", "" },
        { "a", "27\n" },
        // `#!` läuft einmal, sieht die Werte von jetzt und ändert sie
        { "b | G32 = #! a + 1", "" },
        { "a = 1", "" },
        { "b", "28\n" },
        { "#! a + 1", "2\n" },
        { "Hoch || () -> G32 { a += 1. ergo a. }", "" },
        { "#! Hoch()", "2\n" },
        { "#! Hoch()", "3\n" },
        { "a", "3\n" },
        // Zeiger, Texte, Routinenwerte und Lambdas gelten weiter
        { "z | *G32 = &a", "" },
        { "*z = 77", "" },
        { "a", "77\n" },
        { "t | Text = »eins«", "" },
        { "t = »zwei«", "" },
        { "t", "»zwei«\n" },
        // Lokale Variablen haben so viel Platz wie im Programm
        { "Weit || () -> N64 { feld | [1500000]N64. feld[7] = 3. ergo feld[7] + feld[1499999]. }", "" },
        { "Weit()", "3\n" },
        { "f | (G32) -> G32 = (n | G32) -> G32 { ergo n * 2. }", "" },
        { "f(4)", "8\n" },
        { "f = (n | G32) -> G32 { ergo n + a. }", "" },
        { "1 + 1", "2\n" },
        { "f(1)", "78\n" },
        { "Plus || (n | G32) -> G32 { ergo n + 1000. }", "" },
        { "f(1)", "78\n" },
        // `dyn` in einer Variablen
        { "Rechner || vertrag { Rechne || (*ego; x | G32) -> G32. }", "" },
        { "Addierer || schablone { n | G32. }", "" },
        { "impl Rechner für Addierer { Rechne || (*ego; x | G32) -> G32 { ergo ego/n + x. } }", "" },
        { "ad | Addierer = { /n = 5 }", "" },
        { "d | *dyn Rechner = &ad", "" },
        { "d/Rechne(1)", "6\n" },
        { "ad/n = 50", "" },
        { "d/Rechne(1)", "51\n" },
        // Tabellen verweisen auf die der Oberverträge, auch wenn deren `impl` aus einer früheren Eingabe stammt (sss-k537)
        { "Doppelrechner || vertrag | Rechner { Doppelt || (*ego) -> G32 { ergo ego/Rechne(0) * 2. } }", "" },
        { "impl Doppelrechner für Addierer { }", "" },
        { "dd | *dyn Doppelrechner = &ad", "" },
        { "dd/Rechne(2) + dd/Doppelt()", "152\n" },
        { "d = dd", "" },
        { "ad/n = 60", "" },
        { "d/Rechne(1)", "61\n" },
        // Ein Laufzeitfehler behält, was schon geschah, aber nicht die Deklaration
        { "Null || () -> G32 { ergo 0. }", "" },
        { "k | G32 = Hoch() : Null()", NULL },
        { "a", "78\n" },
        { "k", NULL },
        { "k | G32", "" },
        { "k", "0\n" },
        // Der Name eines verworfenen Übersetzungsfehlers ist wieder frei
        { "q | G32 = »falsch«", NULL },
        { "q | Text = »richtig«", "" },
        { "q", "»richtig«\n" },
        // Felder der umgebung behalten ihren Platz, wenn neue dazukommen
        { "#umgebung stufe | G32 = Lauf()", "»lief«\n" },
        { "#umgebung breite | G64 = 9", "" },
        { "umgebung/stufe", "7\n" },
        { "#umgebung verworfen | G32 = 5 : Null()", NULL },
        { "a", "78\n" },
        { "#umgebung neu | G32 = 4", "" },
        { "umgebung/neu", "4\n" },
        { "umgebung/stufe", "7\n" },
        { "umgebung/breite", "9\n" },
        { "umgebung/breite", "9\n" },
        // Ein Symbol aus einer früheren Eingabe lässt sich rufen (sss-dzr)
        { "Selbst || #import \"std/selbst.sss\".", "" },
        { "Add || (l, r | G32) -> G32 { ergo l + r. }", "" },
        { "sym |= Selbst/Info(Add)", "" },
        { "v | G32 = 3", "" },
        { "erg | G32", "" },
        { "ziel | [1]Selbst/Beliebig = { &erg }", "" },
        { "Selbst/Rufe(sym; ziel; &v; &v)", "nichts\n" },
        { "erg", "6\n" },
        { "Rechenart || typ = (G32; G32) -> G32.", "" },
        { "ruf |= Selbst/AlsRoutine(Rechenart; sym)", "" },
        { "ruf(erg; erg)", "12\n" },
        { ":leeren", "REPL-Verlauf geleert.\n" },
        { "a", NULL },
        { "a | G32", "" },
        { "a", "0\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, schritte, sizeof(schritte) / sizeof(schritte[0])) == NULL,
        "Der Zustand der REPL muss bleiben");

    // Ein Modul behält seinen Zustand; ändert sich die Datei, beginnt sie neu
    BIS_text_t modul = bis_text("e/qs_repl_modul.sss");
    BIS_text_t geladen = bis_text("e/qs_repl_geladen.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text(
        "stand | G32 = 100.\nHoch || () -> G32 { stand += 1. ergo stand. }\nFEST || () -> G32 { ergo 2. }\n"
        "fest | G32 = #! FEST().\n#ausgabe »Modul«\n")), "Datei schreiben");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, geladen, bis_text(
        "teil | G32 = 5.\n#ausgabe »Teil«\n")), "Datei schreiben");
    static const QS_repl_schritt_t dateien[] = {
        { "M || #import »e/qs_repl_modul.sss«", "»Modul«\n" },
        { "M/Hoch()", "101\n" },
        { "M/Hoch()", "102\n" },
        { "#lade »e/qs_repl_geladen.sss«", "»Teil«\n" },
        { "teil += 1", "" },
        { "teil", "6\n" },
        { "M/stand", "102\n" },
        { "M/fest", "2\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, dateien, sizeof(dateien) / sizeof(dateien[0])) == NULL,
        "Module und geladene Dateien laufen einmal");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text(
        "stand | G32 = 500.\nHoch || () -> G32 { stand += 2. ergo stand. }\nFEST || () -> G32 { ergo 3. }\n"
        "fest | G32 = #! FEST().\n")), "Datei schreiben");
    static const QS_repl_schritt_t geändert[] = {
        { "y | G32 = M/Hoch()", "" },
        { "y", "502\n" },
        { "M/Hoch()", "504\n" },
        { "M/fest", "3\n" },
        { "teil", "6\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, geändert, sizeof(geändert) / sizeof(geändert[0])) == NULL,
        "Ein geändertes Modul beginnt neu");

    spf_repl_freigeben(repl);
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_comptime_ohne_ergebnis_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_ohne_ergebnis.sss"), bis_text(
        "S || (n | G32) { #ausgabe n. }\n#! S(20).\nF || () -> G32 { #! S(21). ergo 22. }\n"
        "Gen || (x | ?T) -> T { #! S(23). ergo x. }\n")), "Modul schreiben");
#define S "S || (n | G32) { #ausgabe n. }\n"
    // `100` trennt, was beim Erstellen, und was im Programm geschrieben wird
    static const struct { const char* quelle; const char* ausgabe; } fälle[] = {
        // Einmal, so oft die Routine auch gerufen wird; auch auf Dateiebene und hinter `ergo`
        { S "F || () { #! S(1). }\n#! S(2).\nL || () { ergo #! S(3). }\n"
          "Ausführen || () { #ausgabe 100. F(). F(). L(). wenn wahr { #! S(4). } }\n", "1\n2\n3\n4\n100\n" },
        // Was es an Variablen ändert, sieht das Programm nicht
        { "g | G32.\nSetze || () { g = 5. }\nAusführen || () { #! Setze(). #ausgabe g. }\n", "0\n" },
        // In einer Routine, die selbst ein `#!` ruft: einmal, vor diesem
        { S "Q || (n | G32) -> G32 { #! S(1). #ausgabe n. ergo n. }\nq | G32 = #! Q(2).\n"
          "Ausführen || () { #ausgabe 100. #ausgabe Q(q + 1). }\n", "1\n2\n100\n3\n3\n" },
        // Je Ausprägung einmal; eine Vorlage ohne Ausprägung nie
        { S "G || (x | ?T) -> T { #! S(1). ergo x. }\nU || (x | ?T) { #! S(99). }\n"
          "Ausführen || () { #ausgabe 100. #ausgabe G(3). #ausgabe G(4). #ausgabe G(wahr). }\n", "1\n1\n100\n3\n4\nwahr\n" },
        { S "K[T] || schablone { a | T. }\nimpl[T] K[T] { M || (*ego) { #! S(1). } }\n"
          "H || schablone { a | G32. }\nimpl H { M || (*ego) { #! S(2). } }\n"
          "Ausführen || () { #ausgabe 100. k | K[G32]. k/M(). k/M(). h | H. h/M(). }\n", "2\n1\n100\n" },
        // In Modulen, die des Moduls vor denen des Programms
        { "M || #import »e/qs_ohne_ergebnis.sss«.\n" S "#! S(1).\n"
          "Ausführen || () { #ausgabe 100. #ausgabe M/F(). #ausgabe M/F(). #ausgabe M/Gen(7). }\n",
          "20\n21\n1\n23\n100\n22\n22\n7\n" },
    };
#undef S
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "comptime_ohne_ergebnis.sss", fälle[i].quelle, 0);
        TEST_ANNAHME(e.kompilierung_ok && e.vm_ergebnis.erfolgreich, (char*)fälle[i].quelle);
        if (!bis_text_ist_gleich(e.ausgabe_text, bis_text((char*)fälle[i].ausgabe)))
        {
            fprintf(stderr, "\n  Fall %d: »%.*s«\n", (int)i, (int)e.ausgabe_text.größe, e.ausgabe_text.daten);
            TEST_ANNAHME(false, (char*)fälle[i].quelle);
        }
    }

    // In der REPL läuft es mit seiner Eingabe, und die nächsten Eingaben kommen daran vorbei
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &flüchtig, bs, repl);
    static const QS_repl_schritt_t schritte[] = {
        { "S || (n | G32) { #ausgabe n. }", "" },
        { "#! S(1).", "1\n" },
        { "1 + 1", "2\n" },
        { "F || () -> G32 { #! S(2). ergo 3. }", "2\n" },
        { "F()", "3\n" },
        { "G || (x | ?T) -> T { #! S(4). ergo x. }", "" },
        { "a |= G(5)", "4\n" },
        { "a + G(6)", "11\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, schritte, sizeof(schritte) / sizeof(schritte[0])) == NULL, "REPL");
    spf_repl_freigeben(repl);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_comptime_module_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_werte.sss"), bis_text(
        "L || (n | G32) -> G32 { #ausgabe n. ergo n. }\n"
        "a | G32 = #! L(1).\n"
        "Paar || schablone { x | G32. t | Text. }\n"
        "MachPaar || () -> Paar { ergo { /x = L(2); /t = »zwei« }. }\n"
        "p | Paar = #! MachPaar().\n"
        "F || () -> G32 { ergo #! L(3). }\n"
        "Zwei || (n | G32) -> (x | G32; y | G32 = #! L(4)) { ergo x = n. }\n"
        "Gen || (x | ?T) -> G32 { annahme(#! L(5) == 5). ergo 5. }\n"
        "Kiste[T] || schablone { t | T. n | G32 = #! L(6). }\n"
        "impl[T] Kiste[T] { M || (*ego) -> G32 { ergo #! L(7). } }\n"
        "Zeig || vertrag { Vor || (*ego) -> G32 { ergo #! L(8). } }\n"
        "impl Zeig für Paar { }\n"
        "Innen || () -> G32 { k | Kiste[Bool]. ergo k/n. }\n")), "Modul schreiben");
#define MODUL "M || #import »e/qs_werte.sss«.\n"
    // Hinter `100` steht, was das Programm schreibt: dort darf `L` nie laufen
    static const struct { const char* quelle; const char* ausgabe; } fälle[] = {
        { MODUL "Ausführen || () { #ausgabe 100. #ausgabe M/a + M/p/x. #ausgabe M/p/t. #ausgabe M/F(). #ausgabe M/F(). }\n",
          "100\n3\n»zwei«\n3\n3\n" },
        { MODUL "Ausführen || () { #ausgabe 100. u; v |= M/Zwei(1). #ausgabe u + v. #ausgabe M/Gen(1). #ausgabe M/Gen(wahr). }\n",
          "100\n5\n5\n5\n" },
        { MODUL "Ausführen || () { #ausgabe 100. k | M/Kiste[G32]. #ausgabe k/n + k/M(). p | M/Paar. #ausgabe p/Vor(). "
          "#ausgabe M/Innen(). }\n", "100\n13\n8\n6\n" },
        // Je Ausprägung ein eigener Wert
        { "L || (n | N64) -> N64 { #ausgabe n. ergo n. }\nGröße[T] || schablone { t | T. n | N64 = #! L(T/BITS). }\n"
          "Ausführen || () { #ausgabe 100. a | Größe[N8]. b | Größe[G64]. #ausgabe a/n. #ausgabe b/n. }\n",
          "100\n8\n64\n" },
    };
#undef MODUL
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "comptime_module.sss", fälle[i].quelle, 0);
        TEST_ANNAHME(e.kompilierung_ok && e.vm_ergebnis.erfolgreich, (char*)fälle[i].quelle);
        BIS_text_t soll = bis_text((char*)fälle[i].ausgabe);
        BIS_text_t ist = e.ausgabe_text;
        // Was beim Erstellen geschrieben wird, prüft der Vergleich des Endes mit: `100` steht nur einmal davor
        w32 gleich = ist.größe > soll.größe &&
            memcmp(ist.daten + ist.größe - soll.größe, soll.daten, (size_t)soll.größe) == 0;
        if (!gleich)
        {
            fprintf(stderr, "\n  Fall %d: »%.*s«\n", (int)i, (int)ist.größe, ist.daten);
            TEST_ANNAHME(false, (char*)fälle[i].quelle);
        }
    }

    // Ein Fehler in einem `#!` des Moduls ist einer beim Erstellen
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_werte.sss"),
        bis_text("Null || () -> G32 { ergo 0. }\na | G32 = #! 1 : Null().\n")), "Modul schreiben");
    QS_e2e_ergebnis_t falsch = qs_e2e_ausführen(schöpfer, "comptime_module.sss",
        "M || #import »e/qs_werte.sss«.\nAusführen || () { #ausgabe M/a. }\n", 0);
    TEST_ANNAHME(!falsch.kompilierung_ok, "Ein Fehler in einem #! des Moduls muss auffallen");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_einheit_als_argument_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
#define N "N || () { #ausgabe 0. }\n"
    static const struct { const char* quelle; const char* ausgabe; } fälle[] = {
        { N "A || (x | Einheit; y | G32) { #ausgabe y. }\nAusführen || () { A(N(); 1). A(A(N(); 2); 3). }\n", "0\n1\n0\n2\n3\n" },
        { N "A || (x | Einheit) { #ausgabe 1. }\nAusführen || () { #ausgabe 100. A(#! N()). }\n", "0\n100\n1\n" },
        // Generisch mit T = Einheit, auch als Rückgabe und in mehreren Rückgaben
        { N "G || (x | ?T) -> T { ergo x. }\nZwei || (x | ?T) -> (T; G32) { ergo x; 9. }\n"
          "Ausführen || () { G(G(N())). a; b |= Zwei(N()). #ausgabe b. }\n", "0\n0\n9\n" },
        // Über einen Routinenwert und über `dyn`
        { N "A || (x | Einheit; y | G32) -> G32 { ergo y. }\nAusführen || () { f |= A. #ausgabe f(N(); 7). }\n", "0\n7\n" },
        { N "V || vertrag { M || (*ego; x | Einheit) -> G32. }\nP || schablone { a | G32. }\n"
          "impl V für P { M || (*ego; x | Einheit) -> G32 { ergo ego/a. } }\n"
          "Ausführen || () { p | P = { /a = 8 }. #ausgabe p/M(N()). d | *dyn V = &p. #ausgabe d/M(N()). }\n", "0\n8\n0\n8\n" },
        // Als Empfänger
        { N "impl Einheit { M || (*ego) -> G32 { ergo 7. } W || (ego) -> G32 { ergo 8. } }\n"
          "Ausführen || () { #ausgabe N()/M(). #ausgabe N()/W(). }\n", "0\n7\n0\n8\n" },
    };
#undef N
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "einheit_argument.sss", fälle[i].quelle, 0);
        TEST_ANNAHME(e.kompilierung_ok && e.vm_ergebnis.erfolgreich, (char*)fälle[i].quelle);
        if (!bis_text_ist_gleich(e.ausgabe_text, bis_text((char*)fälle[i].ausgabe)))
        {
            fprintf(stderr, "\n  Fall %d: »%.*s«\n", (int)i, (int)e.ausgabe_text.größe, e.ausgabe_text.daten);
            TEST_ANNAHME(false, (char*)fälle[i].quelle);
        }
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_repl_vorspann_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &flüchtig, bs, repl);

    BIS_text_t oben = bis_text("e/qs_vorspann_oben.sss");
    BIS_text_t unten = bis_text("e/qs_vorspann_unten.sss");
    BIS_text_t daten = bis_text("e/qs_vorspann_daten.txt");
    BIS_text_t werte = bis_text("e/qs_vorspann_werte.sss");
#define OBEN "#import »qs_vorspann_unten.sss«.\n" \
        "Form || vertrag { Fläche || (*ego) -> G32. }\n" \
        "Kiste[T] || schablone { wert | T. n | G32. }\n" \
        "impl[T] Kiste[T] { Lege || (*ego; w | T) { ego/wert = w. ego/n += 1. } }\n" \
        "Miss || (f | *dyn Form) -> G32 { ergo f/Fläche(). }\n" \
        "Größer || (a, b | ?T) -> T { wenn a > b { ergo a. } ergo b. }\n" \
        "Bytes || () -> N64 { d | []N8 = #einbetten »qs_vorspann_daten.txt«. ergo d/länge. }\n" \
        "Oben || () -> G32 { ergo Unten() + 1. }\n"
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, oben, bis_text(OBEN)) &&
        bis_bs_datei_schreiben(&bs, unten, bis_text("#umgebung tiefe | G32 = 3.\nUnten || () -> G32 { ergo 10. }\n")) &&
        bis_bs_datei_schreiben(&bs, daten, bis_text("abc")) &&
        bis_bs_datei_schreiben(&bs, werte, bis_text("#parameter ( G | G32 = 1 ).\nWert || () -> G32 { ergo G. }\n")),
        "Dateien schreiben");

    // Eine gescheiterte Eingabe bringt den Import nicht ins Programm
    static const QS_repl_schritt_t anfang[] = {
        { "#import »e/qs_vorspann_oben.sss«. y | G32 = »falsch«", NULL },
        { "Oben()", NULL },
        { "#import »e/qs_vorspann_oben.sss«", "" },
        { "Oben()", "11\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, anfang, sizeof(anfang) / sizeof(anfang[0])) == NULL, "Import");
    SPF_repl_vorspann_t* vorspann = repl->vorspann;
    TEST_ANNAHME(vorspann != NULL, "Die Module müssen analysiert bleiben");

    // Was eine Eingabe an den Modulen ändert, darf die nächste nicht sehen
    static const QS_repl_schritt_t benutzen[] = {
        { "k | Kiste[G32]", "" },
        { "k/Lege(5)", "nichts\n" },
        { "Eigen || schablone { a | G32. }", "" },
        { "e | Kiste[Eigen] = { /wert = { /a = 7 } }", "" },
        { "Größer(3; 9)", "9\n" },
        { "Größer(2,5; 1,5)", "2,5\n" },
        { "e/wert/a + k/wert + k/n", "13\n" },
        { "falsch | Kiste[Unbekannt]", NULL },
        { "Q || schablone { s | G32. }", "" },
        { "impl Form für Q { Fläche || (*ego) -> G32 { ergo ego/s * ego/s. } }", "" },
        { "q | Q = { /s = 4 }", "" },
        { "Miss(&q)", "16\n" },
        { "#umgebung breite | G64 = 9", "" },
        { "umgebung/tiefe", "3\n" },
        { "umgebung/breite", "9\n" },
        { "e/wert/a + Oben()", "18\n" },
        { "g | G32 = #! Größer(Oben(); 4)", "" },
        { "g", "11\n" },
        { "Bytes()", "3\n" },
        { "3 +", NULL },
        { "Miss(&q)", "16\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, benutzen, sizeof(benutzen) / sizeof(benutzen[0])) == NULL,
        "Module zwischen Eingaben");
    TEST_ANNAHME(repl->vorspann == vorspann, "Ohne neuen Import bleibt der Vorspann");

    // Jede beteiligte Datei zählt: mittelbar importiert, eingebettet, kaputt und wieder heil
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, unten, bis_text(
        "#umgebung tiefe | G32 = 4.\nUnten || () -> G32 { ergo 20. }\n")), "Datei schreiben");
    static const QS_repl_schritt_t tiefer[] = { { "Oben()", "21\n" }, { "umgebung/tiefe", "4\n" }, { "Bytes()", "3\n" } };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, tiefer, 3) == NULL, "Mittelbar importierte Datei geändert");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, daten, bis_text("abcde")), "Datei schreiben");
    static const QS_repl_schritt_t eingebettet[] = { { "Bytes()", "5\n" }, { "Bytes()", "5\n" } };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, eingebettet, 2) == NULL, "Eingebettete Datei geändert");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, oben, bis_text("Oben || () -> G32 { ergo »nein«. }\n")), "Datei schreiben");
    static const QS_repl_schritt_t kaputt[] = { { "Oben()", NULL }, { "1 + 1", NULL } };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, kaputt, 2) == NULL, "Fehler im geänderten Modul");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, oben, bis_text(OBEN)), "Datei schreiben");
#undef OBEN
    // Ein Import mit Argumenten hängt vom Programm ab: dann ohne Vorspann
    static const QS_repl_schritt_t argumente[] = {
        { "Oben()", "21\n" },
        { "W || #import »e/qs_vorspann_werte.sss« { /G = 7 }", "" },
        { "W/Wert()", "7\n" },
        { "Oben() + W/Wert()", "28\n" },
        { ":leeren", "REPL-Verlauf geleert.\n" },
        { "Oben()", NULL },
        { "#import »e/qs_vorspann_oben.sss«", "" },
        { "Oben()", "21\n" },
    };
    TEST_ANNAHME(qs_repl_schritte(&sp, repl, argumente, sizeof(argumente) / sizeof(argumente[0])) == NULL,
        "Import mit Argumenten");

    spf_repl_freigeben(repl);
    TEST_ANNAHME(repl->vorspann == NULL, "Freigeben verwirft den Vorspann");
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

typedef struct
{
    const char* zeile;
    const char* ausgabe; // NULL, wenn die Eingabe scheitern soll
} ir_vm_repl_schritt_t;

static Prüfung_Ergebnis
ir_vm_repl_schritte_prüfen(const ir_vm_repl_schritt_t* schritte, size_t anzahl)
{
    BIS_speicher_t dauer = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_repl_t* repl = spf_repl_erstellen(&dauer);
    spf_repl_init(&dauer, &flüchtig, bis_bs(), repl);
    repl->fremd = spf_fremd_erstellen(&dauer);
    for (size_t i = 0; i < anzahl; ++i)
    {
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)schritte[i].zeile), NULL, &puffer);
        TEST_ANNAHME_GL_G32(schritte[i].ausgabe != NULL, erg.erfolgreich, (char*)schritte[i].zeile);
        if (schritte[i].ausgabe != NULL)
        {
            bis_sf_hinzufügen(&dauer, &puffer, '\0');
            TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puffer, 0), schritte[i].ausgabe), (char*)schritte[i].zeile);
        }
    }
    spf_repl_freigeben(repl);
    spf_fremd_freigeben(repl->fremd);
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&dauer);
    return prüfung_ergebnis_erfolg();
}

// Alle Eingaben laufen auf demselben Faden (sss-nnjg): glibc erkennt den Schreiber einer pthread_rwlock_t daran
Prüfung_Ergebnis
ir_vm_prüfer_repl_ein_faden_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const ir_vm_repl_schritt_t schritte[] = {
#if defined(_WIN32)
        { "C || fremd \"kernel32\" { GetCurrentThreadId || () -> N32. }", "" },
        { "Dieser || () -> N64 { ergo C/GetCurrentThreadId(). }", "" },
#else
        { "C || fremd \"c\" { pthread_self || () -> N64. }", "" },
        { "Dieser || () -> N64 { ergo C/pthread_self(). }", "" },
#endif
        { "faden | N64 = Dieser().", "" },
        { "Dieser() == faden", "wahr\n" },
        { "#import \"std/kern.sss\".", "" },
        { "#import \"std/parallel.sss\".", "" },
        { "Dieser() == faden", "wahr\n" }, // auch, wenn erst jetzt Fäden dazukommen
        { "rw | LeseSchreibSperre = {}.", "" },
        { "rw/SchreibenSperren()", "nichts\n" },
        { "rw/SchreibenEntsperren()", "nichts\n" },
        { "rw/LesenSperren()", "nichts\n" },
        { "rw/LesenEntsperren()", "nichts\n" },
        { "rw/SchreibenSperren()", "nichts\n" },
        { "annahme(faden == 0).", NULL }, // ein Laufzeitfehler dazwischen
        { "rw/SchreibenEntsperren()", "nichts\n" },
        { "rw/LesenSperren()", "nichts\n" },
        { "rw/LesenEntsperren()", "nichts\n" },
        // Hängt er in C, bekommt die Sitzung einen neuen
        { "Panisch || (x | *N64) { annahme(*x == 0). }", "" },
        { "Hänge || () { f |= Starten(Panisch; &faden). Schlafen(20000). }", "" },
        { "Hänge()", NULL },
        { "faden = Dieser().", "" },
        { "Dieser() == faden", "wahr\n" },
    };
    return ir_vm_repl_schritte_prüfen(schritte, sizeof(schritte) / sizeof(schritte[0]));
}

Prüfung_Ergebnis
ir_vm_prüfer_repl_fasern_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const ir_vm_repl_schritt_t schritte[] = {
        { "#import \"std/kern.sss\".", "" },
        { "#import \"std/parallel.sss\".", "" },
        { "s | Sperre = {}.", "" },
        { "s/Sperren()", "nichts\n" }, // noch ohne Fasern im Programm
        { "s/Entsperren()", "nichts\n" },
        // Auch danach muss sie mit Fasern noch frei sein (sss-pj00)
        { "rw | LeseSchreibSperre = {}.", "" },
        { "Hin || () { für i | 0..2 { rw/SchreibenSperren(). rw/SchreibenEntsperren(). rw/LesenSperren(). rw/LesenEntsperren(). } "
          "rw/SchreibenSperren(). rw/SchreibenEntsperren(). }", "" },
        { "Hin()", "nichts\n" },
        { "Faser || #import \"std/faser.sss\".", "" },
        { "Hin()", "nichts\n" },
        { "Hin()", "nichts\n" },
        { "fertig | Semaphor = {}.", "" },
        { "zahl | N64 = 0.", "" },
        { "Zähle || (x | *N64) { Schlafen(1). s/Sperren(). *x += 1. s/Entsperren(). fertig/Abgeben(). }", "" },
        { "Viele || () -> N64 { für i | 0..300 { f |= Faser/Starten(Zähle; &zahl). annahme(f/IstIo()). } "
          "für i | 0..300 { fertig/Nehmen(). } ergo zahl. }", "" },
        { "Viele()", "300\n" },
        { "Viele()", "600\n" },
        { "Ewig || (x | *N64) { solange wahr { Schlafen(1). } }", "" },
        { "Lass || () { für i | 0..50 { f |= Faser/Starten(Ewig; &zahl). } }", "" },
        { "Lass()", "nichts\n" }, // enden mit der Eingabe
        { "Panisch || (x | *N64) { annahme(*x == 7). }", "" },
        { "Scheitere || () { f |= Faser/Starten(Panisch; &zahl). Schlafen(20000). }", "" },
        { "Scheitere()", NULL },
        { "Viele()", "900\n" },
    };
    return ir_vm_repl_schritte_prüfen(schritte, sizeof(schritte) / sizeof(schritte[0]));
}

Prüfung_Ergebnis
ir_vm_prüfer_repl_sitzung_und_fehler_reset_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t repl_ps = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t repl_fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    SPF_repl_t* repl = spf_repl_erstellen(&repl_ps);
    spf_repl_init(&repl_ps, &repl_fs, bis_bs(), repl);

    SPF_ausgabe_puffer_t puf = {0};
    bis_sf_init(&puf);

    // 1. Variable & Routine definieren
    SPF_repl_ergebnis_t r1 = spf_repl_zeile_ausführen(repl, bis_text("x | G32 = 10."), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r1.erfolgreich, "REPL Variable-Deklaration fehlgeschlagen");

    SPF_repl_ergebnis_t r2 = spf_repl_zeile_ausführen(repl, bis_text("MalDrei || (a | G32) -> G32 { ergo a * 3. }"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r2.erfolgreich, "REPL Routine-Deklaration fehlgeschlagen");

    // 2. Direkter Ausdruck -> gibt 32 aus
    bis_sf_leeren(&puf);
    SPF_repl_ergebnis_t r3 = spf_repl_zeile_ausführen(repl, bis_text("MalDrei(x) + 2"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r3.erfolgreich, "REPL Ausdrucks-Auswertung fehlgeschlagen");
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "32\n"), "REPL Ausdruck muss '32\\n' ausgeben");

    // 3. Fehlerhafte Zeile -> darf Verlauf NICHT vergiften!
    SPF_repl_ergebnis_t r4 = spf_repl_zeile_ausführen(repl, bis_text("x = »kaputt«."), NULL, NULL);
    TEST_ANNAHME_GL_G32(0, r4.erfolgreich, "Fehlerhafte REPL-Zeile muss fehlschlagen");

    // 4. Naechste Zeile laeuft wieder sauber auf unverdorbenem Zustand!
    bis_sf_leeren(&puf);
    SPF_repl_ergebnis_t r5 = spf_repl_zeile_ausführen(repl, bis_text("MalDrei(x)"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, r5.erfolgreich, "REPL muss nach Fehler sauber weiterarbeiten");
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "30\n"), "REPL muss nach Fehler-Reset '30\\n' ausgeben");

    // Der Schlusspunkt darf fehlen, auch vor einem Kommentar; die Deklaration bleibt erhalten
    SPF_repl_ergebnis_t o1 = spf_repl_zeile_ausführen(repl, bis_text("y | G32 = 1 ## ohne Punkt"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, o1.erfolgreich, "REPL Deklaration ohne Schlusspunkt fehlgeschlagen");
    bis_sf_leeren(&puf);
    SPF_repl_ergebnis_t o2 = spf_repl_zeile_ausführen(repl, bis_text("y + x"), NULL, &puf);
    TEST_ANNAHME_GL_G32(1, o2.erfolgreich, "REPL muss die Deklaration ohne Punkt behalten");
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "11\n"), "REPL muss '11\\n' ausgeben");

    // Eine Zuweisung braucht keinen Schlusspunkt, auch nicht mit Kommentar oder '{ }' am Ende
    static const char* zuweisungen[] = { "y = 4", "y += 2 ## mehr", "y = 6. ## Punkt vor Kommentar", "## nur Kommentar" };
    for (size_t i = 0; i < sizeof(zuweisungen) / sizeof(zuweisungen[0]); ++i)
    {
        SPF_repl_ergebnis_t z = spf_repl_zeile_ausführen(repl, bis_text((char*)zuweisungen[i]), NULL, &puf);
        TEST_ANNAHME_GL_G32(1, z.erfolgreich, "REPL Zuweisung ohne Schlusspunkt fehlgeschlagen");
    }
    bis_sf_leeren(&puf);
    spf_repl_zeile_ausführen(repl, bis_text("y + 1 ## Kommentar am Ausdruck"), NULL, &puf);
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "7\n"), "REPL muss '7\\n' ausgeben");

    // Mehrzeilig: offene Klammern und Köpfe ohne Rumpf warten auf Folgezeilen
    static const struct { const char* zeile; w32 unvollständig; } folge[] = {
        { "Punkt || schablone\n", true },
        { "## Kommentar zwischen Kopf und Rumpf\n", true },
        { "{\n", true },
        { "    a | G32.\n", true },
        { "}\n", false },
        { "Plus || (p | Punkt;\n", true },
        { "    n | G32) -> G32\n", true },
        { "{\n", true },
        { "\n", true },
        { "    ergo p/a + n.\n", true },
        { "}\n", false },
        { "p | Punkt = {\n", true },
        { "    /a = 40 }\n", false },
        { "p = {\n", true },
        { "    /a = 30 }\n", false },
        { "Zwei || (a | G32)\n", true },
        { "\n", false }, // Leerzeile beendet einen Kopf ohne Rumpf
        { "K || (2 + 3)\n", true },
        { "y = K\n", false }, // ebenso eine Zeile, die nicht mit '{' beginnt
        { "f | G32 = (1 +\n", true },
        { ":abbrechen", false },
    };
    for (size_t i = 0; i < sizeof(folge) / sizeof(folge[0]); ++i)
    {
        SPF_repl_ergebnis_t f = spf_repl_zeile_ausführen(repl, bis_text((char*)folge[i].zeile), NULL, &puf);
        TEST_ANNAHME_GL_G32(folge[i].unvollständig, f.unvollständig, "REPL Fortsetzung falsch erkannt");
        if (i != 16) // 'Zwei' ohne Rumpf ist ein Fehler
        {
            TEST_ANNAHME_GL_G32(1, f.erfolgreich, "REPL mehrzeilige Eingabe fehlgeschlagen");
        }
    }
    bis_sf_leeren(&puf);
    spf_repl_zeile_ausführen(repl, bis_text("Plus(p; y)"), NULL, &puf);
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "35\n"), "REPL muss '35\\n' ausgeben");

    // Namen aus einer Mehrfachbindung bleiben erhalten (sss-hndk)
    static const char* bindungen[] = {
        "Beide || (n | G32) -> (G32; G32) { ergo n; n + 1. }",
        "l; r |= Beide(40).", "r = 50", "l =; m |= Beide(60)",
    };
    for (size_t i = 0; i < sizeof(bindungen) / sizeof(bindungen[0]); ++i)
    {
        SPF_repl_ergebnis_t b = spf_repl_zeile_ausführen(repl, bis_text((char*)bindungen[i]), NULL, &puf);
        TEST_ANNAHME_GL_G32(1, b.erfolgreich, "REPL Mehrfachbindung fehlgeschlagen");
    }
    bis_sf_leeren(&puf);
    spf_repl_zeile_ausführen(repl, bis_text("l * 10000 + r * 100 + m"), NULL, &puf);
    bis_sf_hinzufügen(&repl_ps, &puf, '\0');
    TEST_ANNAHME(0 == strcmp(&bis_sf_wert(&puf, 0), "605061\n"), "REPL muss '605061\\n' ausgeben");

    // Knoten von Code und der Rumpf einer Routine in »#!«, auch mehrmals und nach einem Lauf dazwischen
    static const struct { const char* zeile; const char* ausgabe; } knoten[] = {
        { "Ersteller || #import \"std/ersteller.sss\".", "" },
        { "Selbst || #import \"std/selbst.sss\".", "" },
        { "Fünf || () -> G32 { ergo 5. }", "" },
        { "Lies || (s | *Selbst/Symbol) -> Text { weiche Ersteller/Rumpf(s) { /Etwas(k) => { ergo k/Text(). } /Nichts => { } } ergo \"-\". }", "" },
        { "Folge || (n | G32) -> Text { c | Code = #code { 1 }. für i | 1..n { c = #code { #(c) + 1 }. } ergo c/Knoten()/Text(). }", "" },
        { "#! Lies(Selbst/Info(Fünf))", "»{ ergo 5. }«\n" },
        { "#! Folge(3)", "»(1 + 1) + 1«\n" },
        { "#! Folge(2)", "»1 + 1«\n" },
        { "Fünf() + 1", "6\n" },
        { "#! Lies(Selbst/Info(Folge))/länge > 50", "wahr\n" },
    };
    for (size_t i = 0; i < sizeof(knoten) / sizeof(knoten[0]); ++i)
    {
        bis_sf_leeren(&puf);
        spf_repl_zeile_ausführen(repl, bis_text((char*)knoten[i].zeile), NULL, &puf);
        char text[128] = {0}; // länger als ein Stück des Puffers
        for (n64 k = 0; k < bis_sf_anzahl(&puf) && k + 1 < sizeof(text); ++k)
        {
            text[k] = bis_sf_wert(&puf, k);
        }
        if (strcmp(text, knoten[i].ausgabe) != 0)
        {
            printf("\n  %s\n  %s\n", knoten[i].zeile, text);
            TEST_ANNAHME(false, "REPL: Knoten von Code");
        }
    }

    // Eine Variable, die sich über eine Routine selbst liest, meldet erst der Senker (sss-0npp)
    SPF_repl_ergebnis_t kreis = spf_repl_zeile_ausführen(
        repl, bis_text("kreis |= Kreis(). Kreis || () -> G32 { ergo kreis. }"), NULL, NULL);
    TEST_ANNAHME_GL_G32(0, kreis.erfolgreich, "REPL muss den Kreis melden");
    TEST_ANNAHME_GL_G32(1, kreis.fehler_anzahl, "REPL meldet den Kreis genau einmal");

    // Am Ende der Eingabe wird Offenes ausgeführt, wie es ist
    SPF_repl_ergebnis_t a1 = spf_repl_zeile_ausführen(repl, bis_text("Plus(p;"), NULL, NULL);
    TEST_ANNAHME_GL_G32(1, a1.unvollständig, "REPL offener Aufruf muss warten");
    SPF_repl_ergebnis_t a2 = spf_repl_abschließen(repl, NULL, NULL);
    TEST_ANNAHME_GL_G32(0, a2.erfolgreich, "REPL offener Aufruf muss beim Abschluss scheitern");

    // 5. :leeren und :ende
    SPF_repl_ergebnis_t r6 = spf_repl_zeile_ausführen(repl, bis_text(":leeren"), NULL, NULL);
    TEST_ANNAHME_GL_G32(1, r6.erfolgreich, ":leeren fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&repl->verlauf), "Verlauf muss nach :leeren leer sein");

    SPF_repl_ergebnis_t r7 = spf_repl_zeile_ausführen(repl, bis_text(":ende"), NULL, NULL);
    TEST_ANNAHME_GL_G32(1, r7.beenden, ":ende muss beenden=true setzen");

    bis_speicher_arena_zerstören(&repl_fs);
    bis_speicher_arena_zerstören(&repl_ps);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_variante_tagged_union_und_weiche_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "variante_form.sss",
        "Form || variante\n"
        "{\n"
        "    Leer.\n"
        "    Kreis | G32.\n"
        "    Punkt | (G32; G32).\n"
        "    Rechteck | { breite | G32. höhe | G32. }.\n"
        "}\n"
        "Bewerte || (f | Form) -> G32\n"
        "{\n"
        "    @wert | G32 = weiche f\n"
        "    {\n"
        "        /Leer => 1.\n"
        "        /Kreis(r) wenn r > 0 => r * r.\n"
        "        /Punkt(0; *) ∨ /Punkt(*; 0) => 7.\n"
        "        /Punkt(x; y) => x + y.\n"
        "        /Rechteck { /breite; /höhe } als r => {\n"
        "            zwischen |= breite * höhe.\n"
        "            wert zwischen + 100.\n"
        "        }\n"
        "        sonst => -5.\n"
        "    }.\n"
        "    ergo @wert.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    f1 | Form = Form/Leer.\n"
        "    f2 | Form = /Kreis(4).\n"
        "    f3 | Form = Form/Kreis(-2).\n"
        "    f4 | Form = /Punkt(0; 99).\n"
        "    f5 | Form = Form/Punkt(3; 5).\n"
        "    f6 | Form = /Rechteck { /breite = 3; /höhe = 4 }.\n"
        "    ## 1 + 16 + (-5) + 7 + 8 + 112 = 139\n"
        "    ergo Bewerte(f1) + Bewerte(f2) + Bewerte(f3) + Bewerte(f4) + Bewerte(f5) + Bewerte(f6).\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Variante/Weiche-Ausdruck Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Variante/Weiche-Ausdruck Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(139, (g32)e.vm_ergebnis.rückgabe_ganz, "Variante/Weiche-Ausdruck Ergebnis muss 139 sein");

    // Eine `weiche` als Arm einer `weiche` liefert ihren Wert, auch über mehrere Stufen; als Anweisung bleibt sie eine (sss-g623)
    QS_e2e_ergebnis_t innen = qs_e2e_ausführen(schöpfer, "weiche_in_weiche.sss",
        "Opt[T] || variante { Nichts. Etwas | T. }\n"
        "Summe || (a | Opt[G32]; b | Opt[G32]) -> G32\n"
        "{\n"
        "    ergo weiche a { /Etwas(x) => weiche b { /Etwas(y) => x + y. /Nichts => x. }. /Nichts => 1000. }.\n"
        "}\n"
        "Tief || (x | G32) -> G32\n"
        "{\n"
        "    ergo weiche x { 1 => weiche x { 1 => weiche x { 1 => { wert 11. } sonst => 12. }. sonst => 13. }. sonst => 14. }.\n"
        "}\n"
        "Verlassen || (x | G32) -> G32\n"
        "{\n"
        "    h |= weiche x { 1 => weiche x { 1 => { ergo 100. } sonst => { ergo 200. } }. 2 => 7. sonst => 8. }.\n"
        "    ergo h + 1.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    n | G32 = 0.\n"
        "    weiche n { 0 => weiche n { 0 => { n += 2000. } sonst => { n += 1. } } sonst => { n += 5. } }\n"
        "    ergo n + Summe(/Etwas(3); /Etwas(4)) + Summe(/Etwas(3); /Nichts) + Tief(1) + Tief(2) + Verlassen(1) + Verlassen(2).\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, innen.kompilierung_ok, "weiche in weiche: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, innen.vm_ergebnis.erfolgreich, "weiche in weiche: Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(2143, (g32)innen.vm_ergebnis.rückgabe_ganz, "weiche in weiche: Ergebnis muss 2143 sein");

    // Nutzdaten ohne Größe: der Konstruktor muss den Tag liefern, nicht eine Adresse (sss-7od)
    QS_e2e_ergebnis_t leer = qs_e2e_ausführen(schöpfer, "variante_einheit.sss",
        "Opt[T] || variante { Nichts. Etwas | T. }\n"
        "Zähle || (n | *G32) { *n += 1. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    n | G32 = 0.\n"
        "    summe | G32 = 0.\n"
        "    a | Opt[Einheit] = /Etwas(nichts).\n"
        "    b | Opt[Einheit] = Opt[Einheit]/Etwas(Zähle(&n)).\n"
        "    c | Opt[Einheit] = /Nichts.\n"
        "    weiche a { /Etwas(*) => { summe += 1. } /Nichts => { } }\n"
        "    weiche b { /Etwas(x) => { summe += 10. } /Nichts => { } }\n"
        "    weiche c { /Etwas(*) => { } /Nichts => { summe += 100. } }\n"
        "    ergo summe + n * 1000.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, leer.kompilierung_ok, "Variante mit Einheit: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, leer.vm_ergebnis.erfolgreich, "Variante mit Einheit: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1111, (g32)leer.vm_ergebnis.rückgabe_ganz, "Variante mit Einheit: Tag und Seiteneffekt");

    // '==' mit Nutzdaten vergleicht die Marke, nicht die Adresse (sss-4wk)
    QS_e2e_ergebnis_t marken = qs_e2e_ausführen(schöpfer, "variante_vergleich.sss",
        "Farbe || variante { Rot. Grün. Blau | { a | G32. }. }\n"
        "Zeig || variante { Leer. Voll | *G32. }\n"
        "Hole || () -> Farbe { ergo /Grün. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    f | Farbe = Farbe/Grün.\n"
        "    b | Farbe = /Blau { /a = 1 }.\n"
        "    x | G32 = 5.\n"
        "    z | Zeig = /Voll(&x).\n"
        "    summe | G32 = 0.\n"
        "    wenn f == Farbe/Grün { summe += 1. }\n"
        "    wenn /Grün == f { summe += 2. }\n"
        "    wenn Hole() != /Rot { summe += 4. }\n"
        "    wenn b != (Farbe/Grün) { summe += 8. }\n"
        "    wenn z != /Leer { summe += 16. }\n"
        "    wenn f != /Grün ∨ b == /Rot ∨ z == /Leer { summe += 1000. }\n"
        "    ergo summe.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, marken.kompilierung_ok, "Markenvergleich: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, marken.vm_ergebnis.erfolgreich, "Markenvergleich: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(31, (g32)marken.vm_ergebnis.rückgabe_ganz, "Markenvergleich: falsches Ergebnis");

    // Ohne 'Gleich'/'Ordnung' gibt es keinen Wertvergleich
    const char* ohne_gleich[] = { "a == b", "a != /Blau { /a = 1 }", "a < b" };
    for (size_t i = 0; i < sizeof(ohne_gleich) / sizeof(ohne_gleich[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle),
            "Farbe || variante { Rot. Blau | { a | G32. }. }\n"
            "Ausführen || () -> G32 { a | Farbe = /Rot. b | Farbe = /Rot. wenn %s { } ergo 0. }\n",
            ohne_gleich[i]);
        QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "variante_vergleich_fehler.sss", quelle, 0);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Wertvergleich ohne 'Gleich' muss ein Fehler sein");
    }

    // Aggregate haben ohne 'impl' keinen Vergleich: sonst träfe er die Adressen (sss-cdx)
    const char* aggregate[] = { "p == p", "p != p", "p < p", "a == a", "s != s", "d == d", "Ist(p; p)" };
    for (size_t i = 0; i < sizeof(aggregate) / sizeof(aggregate[0]); ++i)
    {
        char quelle[768];
        snprintf(quelle, sizeof(quelle),
            "Zahl || vertrag { Wert || (*ego) -> G32. }\n"
            "P || schablone { x | G32. }\n"
            "impl Zahl für P { Wert || (*ego) -> G32 { ergo ego/x. } }\n"
            "Ist || (a | ?T; b | T) -> Bool { ergo a == b. }\n"
            "Ausführen || () -> G32 { p | P = { /x = 1 }. a | [2]G32 = { 1; 2 }. s | []G32 = a. "
            "d | *dyn Zahl = &p. wenn %s { } ergo 0. }\n",
            aggregate[i]);
        QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "aggregat_vergleich_fehler.sss", quelle, 0);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Vergleich von Aggregaten ohne 'Gleich' muss ein Fehler sein");
    }

    QS_e2e_ergebnis_t gleich = qs_e2e_ausführen(schöpfer, "aggregat_gleich.sss",
        "Gleich || vertrag { IstGleich || (*ego; andere | *Ego) -> Bool. }\n"
        "P || schablone { x | G32. }\n"
        "impl Gleich für P { IstGleich || (*ego; andere | *P) -> Bool { ergo ego/x == andere/x. } }\n"
        "Ist || (a | ?T; b | T) -> Bool { ergo a == b. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    p | P = { /x = 1 }.\n"
        "    q | P = { /x = 1 }.\n"
        "    summe | G32 = 0.\n"
        "    wenn p == q { summe += 1. }\n"
        "    wenn Ist(p; q) { summe += 2. }\n"
        "    wenn p != q { summe += 100. }\n"
        "    ergo summe.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, gleich.kompilierung_ok, "Schablone mit 'Gleich': Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, gleich.vm_ergebnis.erfolgreich, "Schablone mit 'Gleich': Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(3, (g32)gleich.vm_ergebnis.rückgabe_ganz, "Schablone mit 'Gleich': falsches Ergebnis");

    // Feldgrößen stehen beim Übersetzen fest, sonst Fehler statt still 0 (sss-8re)
    QS_e2e_ergebnis_t größen = qs_e2e_ausführen(schöpfer, "feld_größe.sss",
        "N || 10.\n"
        "P || schablone { x | G32. }\n"
        "impl P\n"
        "{\n"
        "    MAX | N64 = 6.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | [N : 2]G32.\n"
        "    b | [N % 4]G32.\n"
        "    c | [(N + 1) * 2 - 2]G32.\n"
        "    d | [P/MAX]G32.\n"
        "    e | [0]G32.\n"
        "    ergo G32(a/länge * 10000 + b/länge * 1000 + c/länge * 10 + d/länge + e/länge).\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, größen.kompilierung_ok, "Konstante Feldgrößen: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, größen.vm_ergebnis.erfolgreich, "Konstante Feldgrößen: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(52206, (g32)größen.vm_ergebnis.rückgabe_ganz, "Konstante Feldgrößen: falsche Längen");

    const char* ohne_größe[] = { "n", "n * 2", "M()", "#! 3 + 4", "-1", "2 - 5", "8 : 0", "G32" };
    for (size_t i = 0; i < sizeof(ohne_größe) / sizeof(ohne_größe[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle),
            "M || () -> G32 { ergo 5. }\n"
            "Ausführen || () -> G32 { n |= 3. f | [%s]G32. ergo 0. }\n",
            ohne_größe[i]);
        QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "feld_größe_fehler.sss", quelle, 0);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Feldgröße ohne festen Wert muss ein Fehler sein");
    }

    // Schreibzugriffe auf 0 Byte große Werte dürfen keinen Nachbarn treffen (sss-hx8)
    QS_e2e_ergebnis_t nachbarn = qs_e2e_ausführen(schöpfer, "einheit_nachbarn.sss",
        "S || schablone { a | G32. e | Einheit. }\n"
        "Leer || schablone { e | Einheit. }\n"
        "M || schablone { l | Leer. a | G32. }\n"
        "MS || () -> S { ergo { /a = 4; /e = nichts }. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    g | [2]S.\n"
        "    g[1]/a = 5.\n"
        "    g[0] = { /a = 7; /e = nichts }.\n"
        "    g[0]/e = nichts.\n"
        "    m | [2]M.\n"
        "    m[1]/a = 3.\n"
        "    leer | Leer = { /e = nichts }.\n"
        "    m[0]/l = leer.\n"
        "    s | S = #! MS().\n"
        "    ergo g[0]/a * 1000 + g[1]/a * 100 + m[1]/a * 10 + s/a.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, nachbarn.kompilierung_ok, "Einheit in Feldern: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, nachbarn.vm_ergebnis.erfolgreich, "Einheit in Feldern: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(7534, (g32)nachbarn.vm_ergebnis.rückgabe_ganz, "Einheit in Feldern: Nachbarwert überschrieben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_weiche_bereiche_text_schablone_und_kurzformen_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "weiche_erweitert.sss",
        "Vektor || schablone { x | G32. y | G32. }\n"
        "WertOpt || variante { Nichts. Etwas | G32. Auch | G32. }\n"
        "Status || variante(N8) { Ok = 0. Fehler = 42. }\n"
        "Klassifiziere || (n | G32) -> G32\n"
        "{\n"
        "    ergo weiche n\n"
        "    {\n"
        "        ..0 => -10.\n"
        "        0..=9 als z => z * 2.\n"
        "        10..20 => 50.\n"
        "        20.. => 100.\n"
        "    }.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    summe | G32 = 0.\n"
        "    ## Bereiche & als: -10 + 10 + 50 + 100 = 150\n"
        "    summe += Klassifiziere(-3) + Klassifiziere(5) + Klassifiziere(15) + Klassifiziere(25).\n"
        "\n"
        "    ## Text-Matching: +20 => 170\n"
        "    t | Text = »hallo«.\n"
        "    summe += weiche t { »welt« => 1. »hallo« => 20. sonst => 0. }.\n"
        "\n"
        "    ## Schablonen-Destrukturierung mit .. und Kurzform: +30 => 200\n"
        "    v | Vektor = { /x = 0; /y = 30 }.\n"
        "    summe += weiche v { Vektor { /x = 0; /y } => y. { /x = 5; .. } => 5. sonst => 0. }.\n"
        "\n"
        "    ## OR-Muster mit gemeinsamen Bindungen: 7*3 + 9*3 = 48 => 248\n"
        "    o1 | WertOpt = /Etwas(7).\n"
        "    o2 | WertOpt = /Auch(9).\n"
        "    summe += weiche o1 { /Etwas(w) ∨ /Auch(w) => w * 3. /Nichts => 0. }.\n"
        "    summe += weiche o2 { /Etwas(w) ∨ /Auch(w) => w * 3. /Nichts => 0. }.\n"
        "\n"
        "    ## Explizite Diskriminante variante(N8): +42 => 290\n"
        "    st | Status = /Fehler.\n"
        "    summe += weiche st { /Ok => 1. /Fehler => 42. }.\n"
        "\n"
        "    ## wenn <muster> = <ausdruck>: +10 => 300\n"
        "    wenn /Etwas(k) = o1 { summe += k + 3. }\n"
        "\n"
        "    ## solange <muster> = <ausdruck>: 3 + 2 + 1 = 6 => 306\n"
        "    zähler | G32 = 3.\n"
        "    cur | WertOpt = /Etwas(zähler).\n"
        "    solange /Etwas(v2) = cur {\n"
        "        summe += v2.\n"
        "        zähler -= 1.\n"
        "        wenn zähler > 0 { cur = /Etwas(zähler). }\n"
        "        sonst { cur = /Nichts. }\n"
        "    }\n"
        "    ergo summe.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Erweiterte Weiche Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Erweiterte Weiche Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(306, (g32)e.vm_ergebnis.rückgabe_ganz, "Erweiterte Weiche Ergebnis muss 306 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_mehrfach_rückgabe_register_und_bindung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "mehrfach_rückgabe.sss",
        "Punkt || schablone { x | G32. y | G32. }\n"
        "Teile || (a | G64; b | G64) -> (G64; G64) {\n"
        "    ergo a : b; a % b.\n"
        "}\n"
        "Vier || (x | G64) -> (G64; G64; G64; G64) {\n"
        "    ergo x; x + 1; x + 2; x + 3.\n"
        "}\n"
        "PunktUndSumme || (x | G32; y | G32) -> (Punkt; G32) {\n"
        "    p | Punkt = { /x = x; /y = y }.\n"
        "    ergo p; x + y.\n"
        "}\n"
        "Ausführen || () -> G64 {\n"
        "    q; r |= Teile(17; 5).\n"             // q=3, r=2 -> +5
        "    q2 | G64; r2 | G64 = Teile(29; 6).\n" // q2=4, r2=5 -> +9
        "    q3; * |= Teile(41; 7).\n"            // q3=5 -> +5
        "    *; r3 |= Teile(41; 7).\n"            // r3=6 -> +6
        "    sum | G64 = q + r + q2 + r2 + q3 + r3.\n" // 25
        "    q; r = Teile(100; 9).\n"             // q=11, r=1 -> +12
        "    sum += q + r.\n"                     // 37
        "    q; * = Teile(50; 8).\n"              // q=6, r bleibt 1 -> +7
        "    sum += q + r.\n"                     // 44
        "    a; b; c; d |= Vier(10).\n"           // 10+11+12+13 = 46
        "    sum += a + b + c + d.\n"             // 90
        "    p; s |= PunktUndSumme(7; 8).\n"      // p/x=7, p/y=8, s=15 -> +30
        "    sum += p/x + p/y + s.\n"             // 120
        "    ergo sum.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Mehrfach-Rueckgabe Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Mehrfach-Rueckgabe Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(120, (g32)e.vm_ergebnis.rückgabe_ganz, "Mehrfach-Rueckgabe Summe muss 120 sein");

    // Je Ziel zuweisen oder deklarieren (sss-6mhq); jede Stelle der Summe gehört zu einer Form
    QS_e2e_ergebnis_t z = qs_e2e_ausführen(schöpfer, "mehrfach_ziele.sss",
        "F || (a | G64) -> (G64; G64) { ergo a; a + 1. }\n"
        "Doppelt || (w | ?T) -> T { x | T = w. { x; y ||= Paar(w). } ergo x. }\n"
        "Paar || (w | ?T) -> (T; T) { ergo w; w. }\n"
        "Ausführen || () -> G64 {\n"
        "    x | G64 = 0.\n"
        "    summe | G64 = 0.\n"
        "    x =; a |= F(1).\n"                       // x=1, a=2
        "    summe += x + a.\n"                       // 3
        "    x; b | G64 = F(10).\n"                   // x=10, b=11
        "    summe += x + b.\n"                       // 24
        "    c |; x = F(20).\n"                       // c=20, x=21
        "    summe += x + c.\n"                       // 65
        "    wenn wahr { x; d ||= F(100). summe += d. }\n" // äußeres x=100, d=101 -> 166
        "    summe += x.\n"                           // 266
        "    { x; e |= F(5000). }\n"                  // `|=` verdeckt weiterhin
        "    summe += x.\n"                           // 366
        "    { x =; x |= F(200). summe += x. }\n"     // außen 200, innen 201 -> 567
        "    summe += x.\n"                           // 767
        "    ergo summe + Doppelt(G64(33)).\n"        // 800
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, z.kompilierung_ok, "Markierte Ziele: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, z.vm_ergebnis.erfolgreich, "Markierte Ziele: Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(800, (g32)z.vm_ergebnis.rückgabe_ganz, "Markierte Ziele: Summe muss 800 sein");

    // Auf Dateiebene führt die Bindung globale Variablen ein (sss-hndk), auch mit Zuweisungen dazwischen
    QS_e2e_ergebnis_t g = qs_e2e_ausführen(schöpfer, "mehrfach_global.sss",
        "P || schablone { x | G64. y | G64. }\n"
        "F || (a | G64) -> (G64; G64) { ergo a; a + 1. }\n"
        "MitP || (a | G64) -> (P; G64) { ergo { /x = a; /y = a + 1 }; a + 2. }\n"
        "vorher | G64 = 1.\n"
        "a; b |= F(vorher + 1).\n"                    // a=2, b=3
        "p; * |= MitP(b).\n"                          // p = { 3; 4 }
        "vorher =; c |= F(20).\n"                     // vorher=20, c=21
        "f | [3]G64. i | G64 = 1.\n"
        "i =; f[i] =; d ||= Drei().\n"                // f[1]=2 (Index vor der Zuweisung), i=0, d=300
        "Drei || () -> (G64; G64; G64) { ergo 0; 2; 300. }\n"
        "u, v | G64 = 5.\n"                           // zwei Variablen, nicht zwei Namen für eine
        "Summe || () -> G64 { ergo a + b + p/x + p/y + vorher + c + f[1] * 1000 + i + d + u + v * 10000. }\n"
        "Ausführen || () -> G64 { b += 10. v = 6. ergo Summe(). }\n",
        0);
    TEST_ANNAHME_GL_G32(1, g.kompilierung_ok, "Globale Bindung: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, g.vm_ergebnis.erfolgreich, "Globale Bindung: Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(62368, (g32)g.vm_ergebnis.rückgabe_ganz, "Globale Bindung: Summe muss 62368 sein");

    // Felder, Elemente und `*zeiger` als Ziele (sss-kb6g)
    QS_e2e_ergebnis_t o = qs_e2e_ausführen(schöpfer, "mehrfach_orte.sss",
        "Option[T] || variante { Nichts. Etwas | T. }\n"
        "P || schablone { x | G64. y | G64. w | [3]G64. }\n"
        "F || (a | G64) -> (G64; G64) { ergo a; a + 1. }\n"
        "Paar || (w | ?T) -> (T; T) { ergo w; w. }\n"
        "Tausche || (a | *P; b | *P) -> (P; P) { ergo *b; *a. }\n"
        "Vielleicht || (n | G64) -> (G64; G64; Option[G64]) {\n"
        "    wenn n < 0 { ergo 0; 0; /Etwas(n). } ergo n; n; /Nichts. }\n"
        "Setze || (p | *P; n | G64) -> (ok | Bool = unwahr; f | Option[G64] = /Nichts) {\n"
        "    p/x; p/w[1] = Vielleicht(n) oder_ergo. ergo ok = wahr. }\n"
        "impl P { Neu || (*ego; n | G64) { mit ego. x; neu ||= F(n). w[2] = neu. } }\n"
        "Gen || (w | ?T) -> T { f | [2]T = { w; w }. f[0]; f[1] = Paar(w). ergo f[1]. }\n"
        "Ausführen || () -> G64 {\n"
        "    p | P. f | [3]G64 = { 0; 0; 0 }. i | G64 = 1. summe | G64 = 0.\n"
        "    p/x; y |= F(1).\n"                            // x=1, y=2
        "    summe += p/x + y.\n"                          // 3
        "    i; f[i] = F(2).\n"                            // der Index gilt vor dem Aufruf: f[1]=3, i=2
        "    summe += i * 10 + f[1].\n"                    // 26
        "    z | *G64 = &f[2]. *z; f[0] = F(4).\n"         // f[2]=4, f[0]=5
        "    summe += f[2] * 10 + f[0].\n"                 // 71
        "    ps | [2]P. ps[0]/x = 100. ps[1]/x = 200.\n"
        "    ps[0]; ps[1] = Tausche(&ps[0]; &ps[1]).\n"    // die Rückgaben zeigen auf die Ziele
        "    summe += ps[0]/x * 10 + ps[1]/x.\n"           // 2171
        "    ok; * |= Setze(&p; 7). wenn ok { summe += p/w[1]. }\n" // 2178
        "    ok; * = Setze(&p; -7). wenn ¬ok { summe += p/x. }\n"   // bei einem Fehler bleibt p, wie es war: 2185
        "    p/Neu(10).\n"
        "    summe += p/x + p/w[2].\n"                     // 2206
        "    ergo summe + Gen(G64(4)).\n"                  // 2210
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, o.kompilierung_ok, "Felder als Ziele: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, o.vm_ergebnis.erfolgreich, "Felder als Ziele: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(2210, (g32)o.vm_ergebnis.rückgabe_ganz, "Felder als Ziele: Summe muss 2210 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_benamte_rückgabe_und_oder_ergo_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "benamt_oder_ergo.sss",
        "FehlerOpt || variante {\n"
        "    Nichts.\n"
        "    Etwas | G32.\n"
        "}\n"
        "final_zähler | G32 = 0.\n"
        "SicherTeilen || (a | G32; b | G32) -> (resultat | G32 = 0; fehler | FehlerOpt = /Nichts) {\n"
        "    wenn b == 0 {\n"
        "        ergo fehler = /Etwas(99).\n"
        "    }\n"
        "    ergo a : b.\n"
        "}\n"
        "SicherDivMod || (a | G32; b | G32) -> (q | G32 = 0; r | G32 = 0; fehler | FehlerOpt = /Nichts) {\n"
        "    wenn b == 0 {\n"
        "        ergo fehler = /Etwas(77).\n"
        "    }\n"
        "    ergo q = a : b; r = a % b.\n"
        "}\n"
        "Rechne || (a | G32; b | G32; c | G32) -> (ergebnis | G32; fehler | FehlerOpt = /Nichts) {\n"
        "    final final_zähler += 1.\n"
        "    x |= SicherTeilen(a; b) oder_ergo.\n"
        "    q; r |= SicherDivMod(x; c) oder_ergo.\n"
        "    ergo ergebnis = q * 10 + r.\n"
        "}\n"
        "FehlerCode || (f | FehlerOpt) -> G32 {\n"
        "    ergo weiche f {\n"
        "        /Nichts => 0.\n"
        "        /Etwas(k) => k.\n"
        "    }.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    summe | G32 = 0.\n"
        "    ## 1. Erfolgspfad: 100:4=25, 25:7=3 Rest 4 -> 34, fehler=0, final=1\n"
        "    e1; f1 |= Rechne(100; 4; 7).\n"
        "    summe += e1 + FehlerCode(f1).\n" // +34
        "    ## 2. Erster oder_ergo Fehlerpfad: e2 muss 0 sein, f2=99, final=2\n"
        "    e2; f2 |= Rechne(100; 0; 7).\n"
        "    summe += e2 * 1000 + FehlerCode(f2).\n" // +99 -> 133
        "    ## 3. Zweiter (Mehrfach-) oder_ergo Fehlerpfad: e3=0, f3=77, final=3\n"
        "    e3; f3 |= Rechne(100; 4; 0).\n"
        "    summe += e3 * 1000 + FehlerCode(f3).\n" // +77 -> 210
        "    ## 4. Direkte partielle benamte Rueckgabe: w0 muss 0 sein, f0=99\n"
        "    w0; f0 |= SicherTeilen(5; 0).\n"
        "    summe += w0 * 1000 + FehlerCode(f0).\n" // +99 -> 309
        "    ## 5. final_zähler muss exakt 3 sein (+30 -> 339)\n"
        "    summe += final_zähler * 10.\n"
        "    ergo summe.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Benamte Rueckgabe & oder_ergo Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Benamte Rueckgabe & oder_ergo Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(339, (g32)e.vm_ergebnis.rückgabe_ganz, "Benamte Rueckgabe & oder_ergo Ergebnis muss 339 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_rückgabe_standards_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "rueckgabe_standards.sss",
        "Fehler || variante { Nichts. Kaputt. }\n"
        "Punkt || schablone { x | G32 = 4. y | G32. }\n"
        "Doppelt || (z | G32) -> G32 { ergo z * 2. }\n"
        "Teilen || (a | G32; b | G32) -> (ergebnis | G32 = -1; fehler | Fehler = /Nichts) {\n"
        "    wenn b == 0 { ergo fehler = /Kaputt. }\n"
        "    ergo a : b.\n"
        "}\n"
        "Alles || () -> (n | G32 = 7; p | Punkt = {}; f | (G32) -> G32 = Doppelt; t | Text = »hallo«) { ergo. }\n"
        "Nur_Zwei || () -> (n | G32 = 7; p | Punkt = {}) { ergo p = { /y = 5 }. }\n"
        "Ende_ohne_ergo || () -> (n | G32 = 11; f | Fehler = /Kaputt) { }\n"
        "Nur_Name || () -> (x | G32; y | G32 = 9) { ergo x = 1. }\n"
        "Reihenfolge || () -> (a | G32; b | G32; c | G32 = 100) { ergo c = 3; b = 2; a = 1. }\n"
        "Weiter || (a | G32) -> (n | G32; fehler | Fehler = /Nichts) { v |= Teilen(a; 2) oder_ergo. ergo v + 1. }\n"
        "Weiter0 || (a | G32) -> (n | G32; fehler | Fehler = /Nichts) { v |= Teilen(a; 0) oder_ergo. ergo v + 1. }\n"
        "Ausführen || () -> G32 {\n"
        "    summe | G32 = 0.\n"
        "    e1; f1 |= Teilen(10; 2). annahme(e1 == 5 ∧ f1 == /Nichts).\n"
        "    e2; f2 |= Teilen(10; 0). annahme(e2 == -1 ∧ f2 == /Kaputt).\n"
        "    n; p; f; t |= Alles(). annahme(n == 7 ∧ p/x == 4 ∧ p/y == 0 ∧ f(3) == 6 ∧ t == »hallo«).\n"
        "    n2; p2 |= Nur_Zwei(). annahme(n2 == 7 ∧ p2/x == 4 ∧ p2/y == 5).\n"
        "    n3; f3 |= Ende_ohne_ergo(). annahme(n3 == 11 ∧ f3 == /Kaputt).\n"
        "    x; y |= Nur_Name(). annahme(x == 1 ∧ y == 9).\n"
        "    a; b; c |= Reihenfolge(). annahme(a == 1 ∧ b == 2 ∧ c == 3).\n"
        "    w; wf |= Weiter(9). annahme(w == 5 ∧ wf == /Nichts).\n"
        "    w0; wf0 |= Weiter0(9). annahme(w0 == 0 ∧ wf0 == /Kaputt).\n"
        "    ergo 42.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Standardwerte von Rückgaben: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Standardwerte von Rückgaben: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, (g32)e.vm_ergebnis.rückgabe_ganz, "Standardwerte von Rückgaben: Ergebnis");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_anfangswert_variante_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "anfangswert_variante.sss",
        "Innen || variante { A = 5. B = 6. }\n"
        "Klein || variante(N8) { Aus = 3. An = 200. }\n"
        "Mit_Null || variante { Leer. Voll | G32. }\n"
        "Halter || schablone { i | Innen. k | Klein. m | Mit_Null. n | G32. }\n"
        "global_innen | Innen.\n"
        "Gib || (p | *G32) -> G32 { ergo *p. }\n"
        "Wähle || (c | Bool; a | *G32; b | *G32) -> G32 {\n"
        "    x | *G32.\n"
        "    wenn c { x = a. } sonst { x = b. }\n"
        "    ergo Gib(x).\n"
        "}\n"
        "Schleife || (a | *G32) -> G32 {\n"
        "    x | *G32.\n"
        "    solange wahr { x = a. raus. }\n"
        "    ergo *x.\n"
        "}\n"
        "Feldweise || (a | *G32) -> G32 {\n"
        "    h | Gemischt.\n"
        "    h/z = a.\n"
        "    h/n = 4.\n"
        "    ergo *h/z + h/n.\n"
        "}\n"
        "Gemischt || schablone { z | *G32. n | G32. }\n"
        "Ausführen || () -> G32 {\n"
        "    i | Innen. k | Klein. ws | [3]Innen. h | Halter.\n"
        "    annahme(i == /A ∧ k == /Aus ∧ ws[2] == /A ∧ h/i == /A ∧ h/k == /Aus ∧ h/m == /Leer).\n"
        "    annahme(global_innen == /A).\n"
        "    h2 | Halter = { /n = 7 }.\n"
        "    annahme(h2/i == /A ∧ h2/k == /Aus ∧ h2/n == 7).\n"
        "    ws2 | [2]Halter.\n"
        "    annahme(ws2[1]/i == /A).\n"
        "    a | G32 = 10. b | G32 = 20.\n"
        "    annahme(Wähle(wahr; &a; &b) == 10 ∧ Wähle(unwahr; &a; &b) == 20).\n"
        "    annahme(Schleife(&a) == 10 ∧ Feldweise(&b) == 24).\n"
        "    ergo 42.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Anfangswert einer Variante: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Anfangswert einer Variante: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, (g32)e.vm_ergebnis.rückgabe_ganz, "Anfangswert einer Variante: Ergebnis");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_bereich_typ_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // Der Zähler hat den Typ der Grenzen (sss-38n)
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "bereich_typ.sss",
        "Nimm64 || (i | N64) -> N64 { ergo i. }\n"
        "Nimm32 || (i | G32) -> G32 { ergo i. }\n"
        "Nimm8 || (i | N8) -> N8 { ergo i. }\n"
        "Ausführen || () -> G32 {\n"
        "    n | N64 = 3. a | N64 = 1. g | G64 = -2. klein | N8 = 255. summe | N64 = 0.\n"
        "    für i | 0..n { summe += Nimm64(i). }\n"          // 0+1+2 = 3
        "    für i | a..n { summe += Nimm64(i). }\n"          // 1+2 = 3
        "    für i | a..=n { summe += Nimm64(i). }\n"         // 1+2+3 = 6
        "    für i | 2..=n { summe += Nimm64(i). }\n"         // 2+3 = 5
        "    für i | n..5 { summe += Nimm64(i). }\n"          // 3+4 = 7
        "    annahme(summe == 24).\n"
        "    zähler | G32 = 0.\n"
        "    für i | 0..4 { zähler += Nimm32(i). }\n"         // zwei Literale: G32, 0+1+2+3
        "    für i | g..=g + 3 { zähler += G32(i). }\n"       // G64, -2-1+0+1
        "    annahme(zähler == 6 - 2).\n"
        "    anzahl | N64 = 0.\n"
        "    für i | 250..=klein { anzahl += 1. wenn Nimm8(i) == 255 { raus. } }\n"
        "    annahme(anzahl == 6).\n"
        "    ergo 42.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Bereichstyp: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Bereichstyp: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, (g32)e.vm_ergebnis.rückgabe_ganz, "Bereichstyp: Ergebnis");

    // Grenzen verschiedener Typen sind ein Fehler
    QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "bereich_gemischt.sss",
        "Ausführen || () -> G32 { a | G32 = 0. n | N64 = 3. für i | a..n { } ergo 0. }\n", 0);
    TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Grenzen verschiedener Typen müssen scheitern");
    // Das alte Verhalten: Eine G32-Grenze und ein Literal bleiben G32
    QS_e2e_ergebnis_t g = qs_e2e_ausführen(schöpfer, "bereich_g32.sss",
        "Ausführen || () -> G32 { a | G32 = 0. s | G32 = 0. für i | a..4 { s += i. } ergo s. }\n", 0);
    TEST_ANNAHME_GL_G32(1, g.kompilierung_ok, "G32-Grenze und Literal: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(6, (g32)g.vm_ergebnis.rückgabe_ganz, "G32-Grenze und Literal: Ergebnis");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_impl_vertrag_und_dyn_dispatch_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "impl_vertrag_dyn.sss",
        "Gleich || vertrag {\n"
        "    IstGleich || (*ego; andere | *Ego) -> Bool.\n"
        "}\n"
        "Ordnung || vertrag | Gleich {\n"
        "    Vergleiche || (*ego; andere | *Ego) -> G32.\n"
        "    IstKleiner || (*ego; andere | *Ego) -> Bool {\n"
        "        ergo ego/Vergleiche(andere) < 0.\n"
        "    }\n"
        "}\n"
        "Addierbar || vertrag {\n"
        "    Addiere || (*ego; andere | *Ego) -> Ego.\n"
        "}\n"
        "Bewertbar || vertrag {\n"
        "    Punkte || (*ego) -> G32.\n"
        "    Skalieren || (*ego; faktor | G32) -> G32.\n"
        "}\n"
        "Quelle || vertrag {\n"
        "    Element | typ.\n"
        "    Lies || (*ego) -> Ego/Element.\n"
        "}\n"
        "Vektor || schablone { x | G32. y | G32. }\n"
        "Kreis  || schablone { r | G32. }\n"
        "impl Vektor {\n"
        "    MAX | G32 = 10.\n"
        "    Neu || (x | G32; y | G32) -> Ego { ergo { /x = x; /y = y }. }\n"
        "    Länge2 || (*ego) -> G32 { ergo ego/x * ego/x + ego/y * ego/y. }\n"
        "}\n"
        "impl G32 {\n"
        "    Verdoppeln || (*ego) -> G32 { ergo *ego * 2. }\n"
        "}\n"
        "impl Gleich für Vektor {\n"
        "    IstGleich || (*ego; andere | *Ego) -> Bool { ergo ego/x == andere/x ∧ ego/y == andere/y. }\n"
        "}\n"
        "impl Ordnung für Vektor {\n"
        "    Vergleiche || (*ego; andere | *Ego) -> G32 { ergo ego/Länge2() - andere/Länge2(). }\n"
        "}\n"
        "impl Addierbar für Vektor {\n"
        "    Addiere || (*ego; andere | *Ego) -> Ego { ergo { /x = ego/x + andere/x; /y = ego/y + andere/y }. }\n"
        "}\n"
        "impl Bewertbar für Vektor {\n"
        "    Punkte || (*ego) -> G32 { ergo ego/x + ego/y. }\n"
        "    Skalieren || (*ego; faktor | G32) -> G32 { ergo (ego/x + ego/y) * faktor. }\n"
        "}\n"
        "impl Bewertbar für Kreis {\n"
        "    Punkte || (*ego) -> G32 { ergo ego/r * ego/r. }\n"
        "    Skalieren || (*ego; faktor | G32) -> G32 { ergo ego/r * faktor. }\n"
        "}\n"
        "impl Quelle für Kreis {\n"
        "    Element || typ = G32.\n"
        "    Lies || (*ego) -> Ego/Element { ergo ego/r + 1. }\n"
        "}\n"
        "Gesamt || (a | *dyn Bewertbar; b | *dyn Bewertbar) -> G32 {\n"
        "    ergo a/Punkte() + b/Skalieren(3).\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    v1 |= Vektor/Neu(3; 4).\n"            // Länge2 = 25, Punkte = 7
        "    v2 |= Vektor/Neu(1; 2).\n"            // Länge2 = 5, Punkte = 3
        "    v3 |= v1 + v2.\n"                     // (4, 6) -> x+y = 10
        "    k  | Kreis = { /r = 5 }.\n"           // Punkte = 25, Skalieren(3) = 15, Lies = 6
        "    sum | G32 = v1/Länge2() + v3/x + v3/y.\n" // 25 + 4 + 6 = 35
        "    wenn v2 < v1 ∧ v2/IstKleiner(&v1) ∧ (v1 == v1) ∧ (v1 != v2) {\n"
        "        sum += 100.\n"                    // 135
        "    }\n"
        "    ## Dynamischer Dispatch ueber *dyn Bewertbar\n"
        "    d1 | *dyn Bewertbar = &v1.\n"
        "    sum += Gesamt(d1; &k).\n"             // 7 + 15 = 22 -> 157
        "    ## UFCS + Erweiterungsmethode auf G32 + assoziierter Typ/Konstante\n"
        "    z | G32 = 4.\n"
        "    sum += Bewertbar/Punkte(&k) + (Vektor als Bewertbar)/Punkte(&v2) + z/Verdoppeln() + k/Lies() + Vektor/MAX.\n"
        "    ## 157 + 25 + 3 + 8 + 6 + 10 = 209\n"
        "    ergo sum.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "impl/vertrag/dyn Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "impl/vertrag/dyn Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(209, (g32)e.vm_ergebnis.rückgabe_ganz, "impl/vertrag/dyn Ergebnis muss 209 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_generiks_monomorph_und_typ_alias_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "generiks_monomorph.sss",
        "Ganz || typ = G32.\n"
        "Gleich || vertrag { IstGleich || (*ego; andere | *Ego) -> Bool. }\n"
        "Ordnung || vertrag | Gleich {\n"
        "    Vergleiche || (*ego; andere | *Ego) -> G32.\n"
        "    IstKleiner || (*ego; andere | *Ego) -> Bool { ergo ego/Vergleiche(andere) < 0. }\n"
        "}\n"
        "impl Gleich für G32 { IstGleich || (*ego; andere | *Ego) -> Bool { ergo *ego == *andere. } }\n"
        "impl Ordnung für G32 { Vergleiche || (*ego; andere | *Ego) -> G32 { ergo *ego - *andere. } }\n"
        "Option[T] || variante {\n"
        "    Nichts.\n"
        "    Etwas | T.\n"
        "}\n"
        "impl[T] Option[T] {\n"
        "    WertOder || (*ego; standard | T) -> T {\n"
        "        ergo weiche *ego {\n"
        "            /Etwas(v) => v.\n"
        "            /Nichts => standard.\n"
        "        }.\n"
        "    }\n"
        "}\n"
        "Paar[A; B = G32] || schablone { links | A. rechts | B. }\n"
        "GleichPaar[T] || typ = Paar[T; T].\n"
        "Matrix[T; N | N64] || schablone {\n"
        "    daten | [N]T.\n"
        "}\n"
        "impl[T; N | N64] Matrix[T; N] {\n"
        "    Dimension || (*ego) -> N64 { ergo N. }\n"
        "}\n"
        "Tausche || (a | *?T; b | *T) {\n"
        "    tmp |= *a.\n"
        "    *a = *b.\n"
        "    *b = tmp.\n"
        "}\n"
        "KleinerAls || (a | *?T | Gleich ∧ Ordnung; b | *T) -> Bool {\n"
        "    ergo a/IstKleiner(b).\n"
        "}\n"
        "Ausführen || () -> G64 {\n"
        "    ## 1. Generische Routine: der Typ kommt aus dem Argument an der ?-Stelle\n"
        "    a | Ganz = 10. b | Ganz = 30.\n"
        "    Tausche(&a; &b).\n"                  // a=30, b=10
        "    c | G64 = 5. d | G64 = 15.\n"
        "    Tausche(&c; &d).\n"             // c=15, d=5
        "    sum | G64 = a + c.\n"                // 30 + 15 = 45
        "    ## 2. Generische Variante Option[T] + generisches impl[T]\n"
        "    o1 | Option[G32] = Option[G32]/Etwas(20).\n"
        "    o2 | Option[G32] = Option[G32]/Nichts.\n"
        "    sum += o1/WertOder(0) + o2/WertOder(7).\n" // 45 + 20 + 7 = 72
        "    ## 3. Standard-Typparameter & generischer typ-Alias\n"
        "    p1 | Paar[G64] = { /links = 8; /rechts = 9 }.\n"
        "    p2 | GleichPaar[G32] = { /links = 11; /rechts = 12 }.\n"
        "    sum += p1/links + p1/rechts + p2/links + p2/rechts.\n" // 72 + 40 = 112
        "    ## 4. Const-Generics Matrix[G32; 4]\n"
        "    m | Matrix[G32; 4] = { /daten = { 1; 2; 3; 4 } }.\n"
        "    wenn m/Dimension() == 4 { sum += 4. }\n"
        "    sum += m/daten[3].\n"                // 112 + 4 + 4 = 120
        "    ## 5. Vertragsschranke auf generischer Routine\n"
        "    wenn KleinerAls(&b; &a) { sum += 50. }\n" // 10 < 30 -> 170
        "    ergo sum.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Generics & Monomorphisierung Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Generics & Monomorphisierung Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(170, (g32)e.vm_ergebnis.rückgabe_ganz, "Generics & Monomorphisierung Ergebnis muss 170 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_speicher_sicherheit_und_modi_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Null-Init, undefiniert, [*]T Arithmetik, Umbruch +%/-%/*%, annahme ok
    QS_e2e_ergebnis_t e1 = qs_e2e_ausführen_mit_modus(schöpfer, "sicherheit_ok.sss",
        "Ausführen || () -> G32 {\n"
        "    null_g | G32.\n"
        "    u | G32 = undefiniert.\n"
        "    u = 10.\n"
        "    a | [4]N8 = { 3; 7; 11; 19 }.\n"
        "    s | []N8 = a.\n"
        "    z | [*]N8 = s/daten.\n"
        "    z2 | [*]N8 = z + 2.\n"
        "    w1 | N8 = N8(250) +% N8(10).\n"   // 4
        "    w2 | N8 = N8(2) -% N8(5).\n"      // 253
        "    w3 | N8 = N8(20) *% N8(20).\n"    // 400 % 256 = 144
        "    annahme(null_g == 0 ∧ s/länge == 4).\n"
        "    ergo null_g + u + z2[0] + z2[1] + w1 + w2 + w3.\n" // 0 + 10 + 11 + 19 + 4 + 253 + 144 = 441
        "}\n",
        0, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e1.kompilierung_ok, "Sicherheit-OK Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e1.vm_ergebnis.erfolgreich, "Sicherheit-OK Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(441, (g32)e1.vm_ergebnis.rückgabe_ganz, "Sicherheit-OK Ergebnis muss 441 sein");

    // 2. Gepruefter Ganzzahl-Ueberlauf: Trap in Debug, Umbruch in ReleaseSchnell
    const char* quell_ueberlauf =
        "Ausführen || () -> G32 {\n"
        "    a | N8 = 250.\n"
        "    b | N8 = 10.\n"
        "    c | N8 = a + b.\n"
        "    ergo G32(c).\n"
        "}\n";
    QS_e2e_ergebnis_t e_ov_dbg = qs_e2e_ausführen_mit_modus(schöpfer, "ov_dbg.sss", quell_ueberlauf, 0, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e_ov_dbg.kompilierung_ok, "Ueberlauf-Test muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e_ov_dbg.vm_ergebnis.erfolgreich, "N8-Ueberlauf muss im Debug-Modus abbrechen");

    QS_e2e_ergebnis_t e_ov_fast = qs_e2e_ausführen_mit_modus(schöpfer, "ov_fast.sss", quell_ueberlauf, 0, SPF_SICHERHEIT_RELEASE_SCHNELL);
    TEST_ANNAHME_GL_G32(1, e_ov_fast.kompilierung_ok, "Ueberlauf-Test ReleaseSchnell muss kompilieren");
    TEST_ANNAHME_GL_G32(1, e_ov_fast.vm_ergebnis.erfolgreich, "Ueberlauf im ReleaseSchnell darf nicht abbrechen");
    TEST_ANNAHME_GL_G32(4, (g32)e_ov_fast.vm_ergebnis.rückgabe_ganz, "N8(250)+N8(10) muss in ReleaseSchnell 4 sein");

    // 3. Index-Grenzenpruefung im Debug-Modus -> Panik
    QS_e2e_ergebnis_t e_bounds = qs_e2e_ausführen_mit_modus(schöpfer, "bounds.sss",
        "Ausführen || () -> G32 {\n"
        "    a | [3]G32 = { 1; 2; 3 }.\n"
        "    i | G32 = 3.\n"
        "    ergo a[i].\n"
        "}\n",
        0, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e_bounds.kompilierung_ok, "Bounds-Test muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e_bounds.vm_ergebnis.erfolgreich, "Index ausserhalb der Grenzen muss Panik ausloesen");

    // 4. annahme(falsch): Panik im Debug-Modus, weggelassen in ReleaseSchnell
    const char* quell_annahme =
        "Ausführen || () -> G32 {\n"
        "    x | G32 = 5.\n"
        "    annahme(x == 99).\n"
        "    ergo x.\n"
        "}\n";
    QS_e2e_ergebnis_t e_ann_dbg = qs_e2e_ausführen_mit_modus(schöpfer, "ann_dbg.sss", quell_annahme, 0, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(0, e_ann_dbg.vm_ergebnis.erfolgreich, "Verletzte annahme muss im Debug-Modus abbrechen");

    QS_e2e_ergebnis_t e_ann_fast = qs_e2e_ausführen_mit_modus(schöpfer, "ann_fast.sss", quell_annahme, 0, SPF_SICHERHEIT_RELEASE_SCHNELL);
    TEST_ANNAHME_GL_G32(1, e_ann_fast.vm_ergebnis.erfolgreich, "annahme wird in ReleaseSchnell nicht geprueft");
    TEST_ANNAHME_GL_G32(5, (g32)e_ann_fast.vm_ergebnis.rückgabe_ganz, "ReleaseSchnell muss 5 zurueckgeben");

    // 5. unerreichbar -> Panik im Debug-Modus
    QS_e2e_ergebnis_t e_unr = qs_e2e_ausführen_mit_modus(schöpfer, "unr.sss",
        "Ausführen || () -> G32 {\n"
        "    unerreichbar.\n"
        "    ergo 0.\n"
        "}\n",
        0, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e_unr.kompilierung_ok, "unerreichbar-Test muss kompilieren");
    TEST_ANNAHME_GL_G32(0, e_unr.vm_ergebnis.erfolgreich, "unerreichbar muss im Debug-Modus Panik ausloesen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_ausgabe_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // Parameter, alloka, globale Adresse, zweites Ergebnis und Routinenadresse
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "ir_ausgabe.sss",
        "g | G32.\n"
        "Zwei || (n | G32) -> (G32; G32) { ergo n; n. }\n"
        "Eins || (n | G32) -> G32 { ergo n. }\n"
        "Ausführen || () -> G32 {\n"
        "    f | (G32) -> G32 = Eins.\n"
        "    a; b |= Zwei(g).\n"
        "    ergo a + b + f(1).\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "IR-Ausgabe: Kompilierung fehlgeschlagen");

    const char* pfad = "e/qs_ir_ausgabe.txt";
    FILE* datei = fopen(pfad, "w+b");
    TEST_ANNAHME(datei != NULL, "IR-Ausgabe: Datei nicht anlegbar");
    spf_ir_modul_ausgeben(e.ir_modul, datei);
    char text[8192] = {0};
    rewind(datei);
    size_t gelesen = fread(text, 1, sizeof(text) - 1, datei);
    fclose(datei);
    remove(pfad);

    TEST_ANNAHME(gelesen > 0, "IR-Ausgabe ist leer");
    const char* erwartet[] = { "param 0", "alloka 4", "global.adr 0", "ergebnis 1", "routine.adr @Eins" };
    for (g32 i = 0; i < 5; ++i)
    {
        TEST_ANNAHME(strstr(text, erwartet[i]) != NULL, "Anweisung fehlt in der IR-Ausgabe");
    }
    return prüfung_ergebnis_erfolg();
}

// Anforderungen im Schleifenrumpf dürfen den Stapel nicht je Durchlauf belegen (sss-3z9)
static const char* qs_schleifen_speicher_programm =
    "P || schablone { x | G32. y | G32. }\n"
    "Paar || (n | G32) -> P { ergo { /x = n; /y = n + 1 }. }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    für i | 1..=20000\n"
    "    {\n"
    "        feld | [100]N64.\n"
    "        wenn feld[7] != 0 { ergo 1. }\n"
    "        feld[7] = 1.\n"
    "    }\n"
    "    n | G32 = 0.\n"
    "    solange Paar(n)/x < 20000\n"
    "    {\n"
    "        p | P.\n"
    "        wenn p/x != 0 { ergo 2. }\n"
    "        p = Paar(n).\n"
    "        p = { /x = p/y; /y = p/x }.\n"
    "        wenn p/x != n + 1 { ergo 3. }\n"
    "        für j | 0..=1 { q | P = { /x = j }. wenn q/y != 0 { ergo 4. } q/y = 9. }\n"
    "        n += 1.\n"
    "        wenn n % 2 == 0 { weiter. }\n"
    "    }\n"
    "    ergo 42.\n"
    "}\n";

Prüfung_Ergebnis
ir_vm_prüfer_schleifen_speicher_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const SPF_sicherheits_modus_e modi[] = { SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL };
    for (g32 i = 0; i < 2; ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen_mit_modus(
            schöpfer, "schleifen_speicher.sss", qs_schleifen_speicher_programm, 0, modi[i]);
        TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Programm muss übersetzen");
        TEST_ANNAHME(e.vm_ergebnis.erfolgreich, "Schleife darf den VM-Speicher nicht erschöpfen");
        TEST_ANNAHME_GL_G32(42, (g32)e.vm_ergebnis.rückgabe_ganz, "Werte beginnen je Durchlauf genullt");
    }
    return prüfung_ergebnis_erfolg();
}

// 16 MiB für lokale Variablen wie nativ; globale Variablen zählen nicht mit (sss-htn)
Prüfung_Ergebnis
ir_vm_prüfer_hauptfaden_speicher_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
#define QS_TIEF "Tief || (n | G32) -> G32 { feld | [100000]N64. feld[n] = 1. wenn n == 0 { ergo 0. } ergo Tief(n - 1) + n. }\n"
    QS_e2e_ergebnis_t passt = qs_e2e_ausführen(schöpfer, "hauptfaden.sss",
        "vorrat | [20000000]N8.\n" QS_TIEF
        "Ausführen || () -> G32 { vorrat[19999999] = 5. ergo Tief(18) + G32(vorrat[19999999]). }\n", 0);
    TEST_ANNAHME_GL_G32(1, passt.kompilierung_ok, "Programm muss übersetzen");
    TEST_ANNAHME(passt.vm_ergebnis.erfolgreich, "Rund 15 MB lokale Variablen müssen in den Hauptfaden passen");
    TEST_ANNAHME_GL_G32(176, (g32)passt.vm_ergebnis.rückgabe_ganz, "Summe über alle Tiefen");

    QS_e2e_ergebnis_t zu_viel = qs_e2e_ausführen(schöpfer, "hauptfaden.sss",
        QS_TIEF "Ausführen || () -> G32 { ergo Tief(25). }\n", 0);
    TEST_ANNAHME_GL_G32(1, zu_viel.kompilierung_ok, "Programm muss übersetzen");
    TEST_ANNAHME(!zu_viel.vm_ergebnis.erfolgreich &&
        bis_text_ist_gleich(zu_viel.vm_ergebnis.fehler_text, bis_text("VM: Speicherüberlauf bei Allokation")),
        "Rund 20 MB müssen als Überlauf gemeldet werden");
#undef QS_TIEF
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_feldstandards_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
#define QS_L "L || schablone { x | G32 = 4. y | G32. }\n"
    const struct { const char* quelle; g32 soll; const char* fall; } fälle[] = {
        { QS_L "Ausführen || () -> G32 { a | L. ergo a/x * 10 + a/y. }\n", 40, "ohne Anfangswert" },
        { QS_L "Ausführen || () -> G32 { a | L = { /y = 1 }. ergo a/x * 10 + a/y. }\n", 41, "ausgelassenes Feld" },
        { QS_L "Ausführen || () -> G32 { a | L = { 7 }. ergo a/x * 10 + a/y. }\n", 70, "positionale Angabe" },
        { QS_L "Ausführen || () -> G32 { a | L = { /x = 9; /y = 6 }. a = { /y = 1 }. ergo a/x * 10 + a/y. }\n",
          41, "Zuweisung eines Literals ersetzt den ganzen Wert" },
        { "P || schablone { x | G32. y | G32. }\n"
          "Ausführen || () -> G32 { a | P = { /x = 1; /y = 2 }. a = { /x = a/y; /y = a/x }. ergo a/x * 10 + a/y. }\n",
          21, "Literal darf das Ziel lesen" },
        { QS_L "Ausführen || () -> G32 { a | L = undefiniert. a/x = 2. ergo a/x. }\n", 2, "undefiniert" },
        { QS_L "A || schablone { innen | L = { /x = 9 }. }\n"
          "Ausführen || () -> G32 { a | A. b | A = { /innen = {} }. ergo a/innen/x * 10 + b/innen/x. }\n",
          94, "verschachtelt" },
        { QS_L "Ausführen || () -> G32 { a | [7]L. s | G32 = 0. für i | 0..7 { s += a[i]/x. } ergo s. }\n", 28, "Feld" },
        { QS_L "g | L.\nAusführen || () -> G32 { ergo g/x. }\n", 4, "global" },
        { QS_L "M || () -> (a | L = {}; n | G32) { ergo n = 1. }\n"
          "Ausführen || () -> G32 { a; n |= M(). ergo a/x * 10 + n. }\n", 41, "benannte Rückgabe" },
        { "Q || () -> G32 { ergo 8. }\nK[T] || schablone { wert | T. marke | G32 = #! Q(). }\n"
          "Ausführen || () -> G32 { a | K[G32]. ergo a/marke. }\n", 8, "generisch mit #!" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "feldstandard.sss", fälle[i].quelle, 0);
        TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, fälle[i].fall);
        TEST_ANNAHME_GL_G32(fälle[i].soll, (g32)e.vm_ergebnis.rückgabe_ganz, fälle[i].fall);
    }
#undef QS_L

    QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "feldstandard_laufzeit.sss",
        "Q || () -> G32 { ergo 8. }\nL || schablone { x | G32 = Q(). }\n"
        "Ausführen || () -> G32 { a | L. ergo a/x. }\n", 0);
    TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Ein Laufzeitwert als Feldstandard muss abgelehnt werden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_umgebung_und_mit_umgebung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "umgebung_lifo.sss",
        "#umgebung stufe | G32 = 10.\n"
        "#umgebung faktor | G32 = 2.\n"
        "LiesStufe || (s | G32 = umgebung/stufe) -> G32 { ergo s. }\n"
        "FrühErgo || () -> G32 {\n"
        "    mit umgebung/stufe = 99 {\n"
        "        ergo LiesStufe().\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    sum | G32 = LiesStufe() * umgebung/faktor.\n" // 10 * 2 = 20
        "    mit umgebung/stufe = 5 {\n"
        "        sum += LiesStufe().\n"                    // 25
        "        neue | Umgebung = umgebung.\n"
        "        neue/stufe = 7.\n"
        "        neue/faktor = 3.\n"
        "        mit umgebung = neue {\n"
        "            sum += LiesStufe() * umgebung/faktor.\n" // 25 + 21 = 46
        "        }\n"
        "        sum += LiesStufe() * umgebung/faktor.\n"  // 46 + 10 = 56
        "    }\n"
        "    ## Wiederherstellung nach fruehem ergo & Schleifen-raus\n"
        "    sum += FrühErgo().\n"                         // 56 + 99 = 155
        "    sum += LiesStufe().\n"                        // 155 + 10 = 165
        "    i | G32 = 0.\n"
        "    solange i < 3 {\n"
        "        mit umgebung/stufe = 40 {\n"
        "            sum += LiesStufe().\n"                // 165 + 40 = 205
        "            raus.\n"
        "        }\n"
        "        i += 1.\n"
        "    }\n"
        "    sum += LiesStufe().\n"                        // 205 + 10 = 215
        "    ergo sum.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Umgebung-E2E Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Umgebung-E2E Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(215, (g32)e.vm_ergebnis.rückgabe_ganz, "Umgebung-E2E Ergebnis muss 215 sein");

    // Aus `mit umgebung.` sichtbare Namen lesen immer die gerade gültige Umgebung
    QS_e2e_ergebnis_t alias = qs_e2e_ausführen(schöpfer, "umgebung_mit.sss",
        "#umgebung stufe | G32 = 1.\n"
        "Ausführen || () -> G32 {\n"
        "    mit umgebung.\n"
        "    sum | G32 = stufe.\n"                  // 1
        "    mit umgebung/stufe = 3 {\n"
        "        sum = sum * 10 + stufe.\n"         // 13
        "        neue | Umgebung = umgebung.\n"
        "        neue/stufe = 5.\n"
        "        mit umgebung = neue { sum = sum * 10 + stufe. }\n" // 135
        "    }\n"
        "    ergo sum * 10 + stufe.\n"              // 1351
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, alias.kompilierung_ok, "mit-umgebung-Alias: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1351, (g32)alias.vm_ergebnis.rückgabe_ganz, "Aliase muessen der gueltigen Umgebung folgen");

    // Eine neu gebildete Umgebung bekommt die #umgebung-Standards
    QS_e2e_ergebnis_t leer = qs_e2e_ausführen(schöpfer, "umgebung_leer.sss",
        "L || schablone { x | G32 = 4. }\n"
        "#umgebung stufe | G32 = 7.\n"
        "#umgebung eigene | L = { /x = 9 }.\n"
        "Ausführen || () -> G32 {\n"
        "    a | Umgebung.\n"
        "    b | Umgebung = { /eigene = {} }.\n"
        "    viele | [3]Umgebung.\n"
        "    sum | G32 = a/stufe + a/eigene/x + b/stufe + b/eigene/x + viele[2]/stufe.\n" // 7+9+7+4+7 = 34
        "    mit umgebung/stufe = 3 {\n"
        "        mit umgebung = {} { sum = sum * 10 + umgebung/stufe. }\n"             // 347
        "        sum = sum * 10 + umgebung/stufe.\n"                                  // 3473
        "    }\n"
        "    ergo sum.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, leer.kompilierung_ok, "Umgebung = {}: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(3473, (g32)leer.vm_ergebnis.rückgabe_ganz, "Umgebung = {} muss die #umgebung-Standards tragen");

    // Hauptprogramm und importiertes Modul teilen sich eine umgebung (d/umgebung_modul.sss)
    QS_e2e_ergebnis_t module = qs_e2e_ausführen(schöpfer, "d/umgebung_haupt.sss",
        "#umgebung stufe | G32 = 5.\n"
        "Modul || #import \"umgebung_modul.sss\".\n"
        "Ausführen || () -> G32 {\n"
        "    sum | G32 = umgebung/stufe * 100 + Modul/Breite().\n"          // 521
        "    mit umgebung/stufe = 9 {\n"
        "        sum = sum * 100 + Modul/Leise().\n"                        // 52120
        "        mit umgebung = {} { sum = sum * 10 + umgebung/stufe. }\n"  // 521205
        "    }\n"
        "    ## Felder des Moduls sind beim Importeur sichtbar und ersetzbar\n"
        "    mit umgebung/einrückung = umgebung/einrückung + 2 { sum = sum * 100 + Modul/Breite(). }\n" // 52120541
        "    ergo sum.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, module.kompilierung_ok, "umgebung über Module: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(52120541, (g32)module.vm_ergebnis.rückgabe_ganz, "Module müssen dieselbe umgebung sehen");

    // Standardargumente gelten im Namensraum der Deklaration, `umgebung` darin beim Aufruf (sss-qvo)
    QS_e2e_ergebnis_t standard = qs_e2e_ausführen(schöpfer, "d/standardargumente_haupt.sss",
        "Modul || #import \"standardargumente_modul.sss\".\n"
        "GRENZE || 7.\n"
        "Lies || (x | G32 = GRENZE) -> G32 { ergo x. }\n"
        "Gen || (?T | typ; x | G32 = GRENZE) -> G32 { ergo x. }\n"
        "Ausführen || () -> G32 {\n"
        "    GRENZE | G32 = 1.\n"
        "    SCHRITT | G32 = 1.\n"
        "    @umgebung | G32 = 3.\n"
        "    s | Modul/Summe = {}.\n"
        "    v | *dyn Modul/Zähler = &s.\n"
        "    stand |= v/Weiter().\n"                                        // 100
        "    sum | G32 = Lies() * 1000 + Gen(G32) * 100 + Modul/Erhöhe(1) + stand.\n" // 7901
        "    sum = sum * 100 + Modul/Vervielfache(5).\n"                   // 790110
        "    mit umgebung/faktor = 3 { sum = sum * 100 + Modul/Vervielfache(5). }\n" // 79011015
        "    ergo sum * 10 + @umgebung.\n"                                   // 790110153
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, standard.kompilierung_ok, "Standardargumente: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(790110153, (g32)standard.vm_ergebnis.rückgabe_ganz,
        "Standardargumente dürfen die Namen des Aufrufers nicht sehen");

    // #umgebung-Standards dürfen Routinen aufrufen; ausgewertet wird einmal beim Start
    QS_e2e_ergebnis_t aufruf = qs_e2e_ausführen(schöpfer, "umgebung_aufruf.sss",
        "z | G32.\n"
        "F || () -> G32 { z = z + 1. ergo z. }\n"
        "#umgebung g | G32 = F().\n"
        "Eins || () -> G32 { ergo 1. }\n"
        "#umgebung h | G32 = #! Eins() + 4.\n"
        "Ausführen || () -> G32 {\n"
        "    a | Umgebung = {}.\n"
        "    b | Umgebung = {}.\n"
        "    ergo umgebung/g * 1000 + umgebung/h * 100 + (a/g + b/g) * 10 + z.\n" // 1521
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, aufruf.kompilierung_ok, "#umgebung mit Aufruf: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1521, (g32)aufruf.vm_ergebnis.rückgabe_ganz, "#umgebung-Standard wird einmal ausgewertet");

    // std/speicher.sss gibt speicherwirt und temp_speicherwirt einen Standard: ab Programmstart,
    // schon für globale Initialisierungen, und in neu gebildeten Werten
    QS_e2e_ergebnis_t wirt = qs_e2e_ausführen(schöpfer, "umgebung_wirt.sss",
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Länge || () -> N64 { b; f |= AnfordernBytes(8). annahme(f == Fehler/KeinFehler). ergo b/länge. }\n"
        "start | N64 = Länge().\n"
        "Ausführen || () -> G32 {\n"
        "    sum | N64 = start * 100 + Länge().\n"
        "    mit umgebung = {} { sum = sum * 100 + Länge(). }\n"
        "    t; f |= AnfordernBytes(3; umgebung/temp_speicherwirt).\n"
        "    ergo G32(sum * 10 + t/länge).\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, wirt.kompilierung_ok, "Standard-Speicherwirt: Kompilierung fehlgeschlagen");
    BIS_speicher_t* sp = schöpfer->pspeicher;
    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(sp, wirt.ir_modul, spf_diagnostik(sp));
    TEST_ANNAHME(artefakt != NULL, "Standard-Speicherwirt: VM-Übersetzung");
    SPF_fremd_t* fremd = spf_fremd_erstellen(sp);
    FILE* warnungen = tmpfile();
    TEST_ANNAHME(warnungen != NULL, "Standard-Speicherwirt: Datei für Warnungen");
    SPF_backend_optionen_t wirt_opt = { .fremd = fremd, .warnung_ausgabe = warnungen };
    SPF_backend_ergebnis_t wirt_erg = vm.Ausführen(sp, artefakt, bis_text("Ausführen"), wirt_opt);
    spf_fremd_freigeben(fremd);
    // Die drei Aufrufe von Länge geben nie frei; der Block aus temp_speicherwirt zählt nicht
    char warnung[256] = {0};
    rewind(warnungen);
    size_t gelesen = fread(warnung, 1, sizeof(warnung) - 1, warnungen);
    fclose(warnungen);
    TEST_ANNAHME(gelesen > 0 && strstr(warnung, "Speicherleck") != NULL && strstr(warnung, "umgebung/speicherwirt: 3") != NULL,
        "Im Modus debug muss der Prüfwirt das Leck melden");

    // Eine Freigabe ohne offene Anforderung wird gemeldet; der Standard liegt über dem Haldenwirt
    QS_e2e_ergebnis_t doppelt = qs_e2e_ausführen(schöpfer, "umgebung_doppelt.sss",
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G32 {\n"
        "    b; f |= AnfordernBytes(8).\n"
        "    final FreigebenBytes(b).\n"
        "    FreigebenBytes(b).\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, doppelt.kompilierung_ok, "Doppelte Freigabe: Kompilierung fehlgeschlagen");
    artefakt = vm.Übersetzen(sp, doppelt.ir_modul, spf_diagnostik(sp));
    fremd = spf_fremd_erstellen(sp);
    warnungen = tmpfile();
    TEST_ANNAHME(artefakt != NULL && warnungen != NULL, "Doppelte Freigabe: Vorbereitung");
    SPF_backend_optionen_t doppelt_opt = { .fremd = fremd, .warnung_ausgabe = warnungen };
    SPF_backend_ergebnis_t doppelt_erg = vm.Ausführen(sp, artefakt, bis_text("Ausführen"), doppelt_opt);
    spf_fremd_freigeben(fremd);
    memset(warnung, 0, sizeof(warnung));
    rewind(warnungen);
    gelesen = fread(warnung, 1, sizeof(warnung) - 1, warnungen);
    fclose(warnungen);
    TEST_ANNAHME(doppelt_erg.erfolgreich, "Doppelte Freigabe: VM-Ausführung");
    TEST_ANNAHME(gelesen > 0 && strstr(warnung, "Doppelte Freigaben") != NULL && strstr(warnung, "Speicherleck") == NULL,
        "Im Modus debug muss die doppelte Freigabe gemeldet werden");
    TEST_ANNAHME(wirt_erg.erfolgreich, "Standard-Speicherwirt: VM-Ausführung");
    TEST_ANNAHME_GL_G32(80808 * 10 + 3, (g32)wirt_erg.rückgabe_ganz, "Standard-Speicherwirt muss überall gesetzt sein");

    // Nur wer den Wirt aus der umgebung liest, gilt als fremd; vor dem Lauf zählt er nie
    QS_e2e_ergebnis_t ohne = qs_e2e_ausführen(schöpfer, "umgebung_ohne_wirt.sss",
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G32 { ergo 0. }\n",
        0);
    TEST_ANNAHME_GL_G32(1, ohne.kompilierung_ok, "Ohne Speicherwirt: Kompilierung fehlgeschlagen");
    TEST_ANNAHME(spf_ir_fremd_erreichbar(sp, ohne.ir_modul, ohne.ir_modul->haupt_routine_id) == NULL,
        "Ein ungenutzter Standard-Speicherwirt macht das Programm nicht fremd");
    TEST_ANNAHME(spf_ir_fremd_erreichbar(sp, wirt.ir_modul, wirt.ir_modul->haupt_routine_id) != NULL,
        "Wer den Standard-Speicherwirt liest, erreicht fremden Code");
    TEST_ANNAHME(spf_ir_fremd_ausdrücklich_erreichbar(sp, wirt.ir_modul, wirt.ir_modul->haupt_routine_id) == NULL,
        "Vor dem Lauf zählt der Standard-Speicherwirt nicht");

    const char* abgelehnt[] = {
        "#umgebung stufe | G32 = 1.\nAusführen || () -> G32 { schiebe_umgebung/stufe = 3 { } ergo 0. }\n",
        "#umgebung stufe | G32 = 1.\nAusführen || () -> G32 { mit umgebung/stufe/x = 3 { } ergo 0. }\n",
        "#umgebung stufe | G32 = 1.\nAusführen || () -> G32 { mit umgebung. stufe = 3. ergo 0. }\n",
        "Ausführen || () -> G32 { x | G32 = 1. mit x = 3 { } ergo 0. }\n",
        // Der Vertrag allein genügt nicht: ohne std/speicher.sss gibt es keinen Standard
        "#import \"std/kern.sss\".\nAusführen || () -> G32 { w | *dyn Speicherwirt = umgebung/speicherwirt. ergo 0. }\n",
    };
    for (g32 i = 0; i < 5; ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "umgebung_fehler.sss", abgelehnt[i], 0);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Unzulaessige Form muss abgelehnt werden");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_speicherwirt_und_ea_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "d/test_speicherwirt_ea.sss",
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "BenutzeWirt || (anzahl | N64; w | *dyn Speicherwirt = umgebung/speicherwirt) -> (summe | G64; f | Fehler) {\n"
        "    b |= AnfordernBytes(anzahl; w) oder_ergo.\n"
        "    final FreigebenBytes(b; w).\n"
        "    b[0] = 10.\n"
        "    b[1] = 20.\n"
        "    b[2] = 30.\n"
        "    ergo b[0] + b[1] + b[2]; /KeinFehler.\n"
        "}\n"
        "Ausführen || () -> G64 {\n"
        "    ## 1. Pufferwirt + Prüfwirt ueber mit umgebung/speicherwirt (leckfrei)\n"
        "    roh | [256]N8.\n"
        "    basis |= Pufferwirt/Neu(roh).\n"
        "    prüf |= Prüfwirt/Neu(&basis).\n"
        "    sum | G64 = 0.\n"
        "    mit umgebung/speicherwirt = &prüf {\n"
        "        s; f |= BenutzeWirt(8).\n"
        "        weiche f { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "        sum += s.\n" // 60
        "    }\n"
        "    annahme(¬prüf/HatLeck()).\n"
        "    annahme(prüf/gesamt_anforderungen == 1 ∧ prüf/gesamt_freigaben == 1).\n"
        "    ## 2. PruefWirt erkennt echtes Speicherleck\n"
        "    leck_roh | [64]N8.\n"
        "    leck_basis |= Pufferwirt/Neu(leck_roh).\n"
        "    leck_prüf |= Prüfwirt/Neu(&leck_basis).\n"
        "    leck_dyn | *dyn Speicherwirt = &leck_prüf.\n"
        "    bl; fl |= AnfordernBytes(8; leck_dyn).\n"
        "    weiche fl { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    annahme(bl/länge == 8 ∧ leck_prüf/HatLeck()).\n"
        "    ## 3. Arenawirt + Zuruecksetzen\n"
        "    arena_roh | [128]N8.\n"
        "    arena |= Arenawirt/Neu(arena_roh).\n"
        "    arena_dyn | *dyn Speicherwirt = &arena.\n"
        "    b1; f1 |= AnfordernBytes(16; arena_dyn).\n"
        "    weiche f1 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    annahme(b1/länge == 16 ∧ arena/Belegt() >= 16).\n"
        "    arena/Zurücksetzen().\n"
        "    annahme(arena/Belegt() == 0).\n"
        "    ## 4. Gepufferte E/A: PufferSchreiber -> PufferLeser + Suchbar\n"
        "    ziel | [64]N8.\n"
        "    quelle |= PufferSchreiber/Neu(ziel).\n"
        "    s_puf | [16]N8.\n"
        "    schreiber |= Schreiber/Neu(&quelle; s_puf).\n"
        "    e1 |= schreiber/SchreibeN32(123456).\n"
        "    weiche e1 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    e2 |= schreiber/SchreibeByte(42).\n"
        "    weiche e2 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    e3 |= schreiber/Durchlüften().\n"
        "    weiche e3 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    lese_q |= PufferLeser/Neu(quelle/Inhalt()).\n"
        "    l_puf | [8]N8.\n"
        "    leser |= Leser/Neu(&lese_q; l_puf).\n"
        "    z; lf1 |= leser/LeseN32().\n"
        "    weiche lf1 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    annahme(z == 123456).\n"
        "    byte; lf2 |= leser/LeseByte().\n"
        "    weiche lf2 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    annahme(byte == 42).\n"
        "    ## Zurueckspulen per *dyn Suchbar\n"
        "    suchbar | *dyn Suchbar = &lese_q.\n"
        "    np; sf |= suchbar/Springe(4; /Anfang).\n"
        "    weiche sf { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    annahme(np == 4 ∧ suchbar/Position() == 4).\n"
        "    leser2 |= Leser/Neu(&lese_q; l_puf).\n"
        "    b_nochmal; lf3 |= leser2/LeseByte().\n"
        "    weiche lf3 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    annahme(b_nochmal == 42).\n"
        "    ergo sum + b_nochmal.\n" // 60 + 42 = 102
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Speicherwirt & E/A Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Speicherwirt & E/A Ausfuehrung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(102, (g32)e.vm_ergebnis.rückgabe_ganz, "Speicherwirt & E/A Ergebnis muss 102 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_mit_felder_methoden_parameter_und_module_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiEinlesen = qs_e2e_modul_vfs_lesen;
    SPF_schöpfer_t lokal = spf_schöpfer(schöpfer->pspeicher, schöpfer->pspeicher, bs);

    QS_e2e_ergebnis_t e = qs_e2e_ausführen(&lokal, "e2e/app.sss",
        "W || #import »werte.sss«.\n"
        "mit W.\n"
        "Punkt || schablone { x | G32. y | G32. }\n"
        "Halter || schablone { punkt | *Punkt. }\n"
        "Kiste[T] || schablone { inhalt | T. }\n"
        "impl Punkt {\n"
        "    EINS | G32 = 1.\n"
        "    Summe || (*ego) -> G32 { mit ego. ergo x + y. }\n"
        "    Neu || (n | G32) -> Punkt { p | Punkt = { /x = n; /y = n }. ergo p. }\n"
        "}\n"
        "Schiebe || (mit p | *Punkt) { x = x + 10. }\n"
        "LiesY || (mit p | Punkt) -> G32 { ergo y. }\n"
        "Ausführen || () -> G32 {\n"
        "    p | Punkt = { /x = 1; /y = 2 }.\n"
        "    q | Punkt = { /x = 50; /y = 60 }.\n"
        "    {\n"
        "        mit p.\n"
        "        x = 5.\n"                          /* Alias: ändert p/x */
        "        annahme(p/x == 5).\n"
        "        annahme(Summe() == 7).\n"
        "        annahme(EINS == 1).\n"
        "        n |= Neu(4).\n"
        "        annahme(n/y == 4).\n"
        "    }\n"
        "    Schiebe(&p).\n"
        "    annahme(p/x == 15 ∧ LiesY(p) == 2).\n"
        "    h | Halter = { /punkt = &p }.\n"
        "    {\n"
        "        mit h/punkt.\n"
        "        h/punkt = &q.\n"                    /* Pfad wurde bei »mit« einmal ausgewertet */
        "        annahme(x == 15).\n"
        "    }\n"
        "    {\n"
        "        mit p/{y}.\n"
        "        x |= 1000.\n"                       /* nicht ausgewählt, daher frei */
        "        annahme(x + y == 1002).\n"
        "    }\n"
        "    k | Kiste[G32] = { /inhalt = 3 }.\n"
        "    {\n"
        "        mit k.\n"
        "        annahme(inhalt == 3).\n"
        "    }\n"
        "    paar | Paar = { /a = 1; /b = 2 }.\n"
        "    grund = grund + paar/b.\n"
        "    ergo Dreifach(p/x) + grund.\n"          /* 45 + 102 */
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "mit-E2E-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "mit-E2E-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(147, (g32)e.vm_ergebnis.rückgabe_ganz, "mit-E2E muss 147 liefern");

    // Typ aus einem Modul: Fälle in Standardwerten und Konstanten der Dateiebene, eine Ausprägung über ihren Alias
    QS_e2e_ergebnis_t t = qs_e2e_ausführen(&lokal, "e2e/typen.sss",
        "F || #import »farben.sss«.\n"
        "mit F/Farbe.\n"
        "ZAHL || STD + 1.\n"
        "Wahl || variante { Ja. Nein. }\n"
        "Kiste[T] || variante { Voll | T. Leer. }\n"
        "Zahlkiste || typ = Kiste[G32].\n"
        "IstGrün || (f | F/Farbe = Rot) -> Bool { ergo f == Grün. }\n"
        "Ausführen || () -> G32 {\n"
        "    annahme(¬IstGrün() ∧ IstGrün(Grün) ∧ IstGrün(F/Heim())).\n"
        "    {\n"
        "        mit Wahl/{Ja}.\n"
        "        w | Wahl = Ja.\n"
        "        Nein |= 3.\n"                      /* nicht ausgewählt, daher frei */
        "        annahme(w == /Ja ∧ Nein == 3).\n"
        "    }\n"
        "    mit Zahlkiste.\n"
        "    k | Zahlkiste = Voll(7).\n"
        "    n | G32 = weiche k { /Voll(v) => v. /Leer => 0. }.\n"
        "    ergo ZAHL + n.\n"                      /* 43 + 7 */
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, t.kompilierung_ok, "mit auf Typen: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, t.vm_ergebnis.erfolgreich, "mit auf Typen: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(50, (g32)t.vm_ergebnis.rückgabe_ganz, "mit auf Typen muss 50 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_mit_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiEinlesen = qs_e2e_modul_vfs_lesen;

    static const char* fälle[] = {
        /* Konflikt mit lokalem Namen */
        "Ausführen || () { x |= 1. p | P. mit p. }",
        /* zweites mit */
        "Ausführen || () { p | P. q | P. mit p. mit q. }",
        /* Konflikt mit globalem Namen */
        "x | G32 = 1. Ausführen || () { p | P. mit p. }",
        /* spätere Deklaration im selben Block */
        "Ausführen || () { p | P. mit p. x |= 1. }",
        /* unbekannter Name in der Auswahl */
        "Ausführen || () { p | P. mit p/{z}. }",
        /* kein Modul und keine Schablone */
        "Ausführen || () { a |= 1. mit a. }",
        /* Typ ohne Fälle, Konstanten und Funktionen */
        "Ausführen || () { mit P. }",
        /* Ausdruck statt Name oder Pfad */
        "H || () -> P { p | P. ergo p. } Ausführen || () { mit H(). }",
        /* Sichtbarkeit endet mit dem Block */
        "Ausführen || () { p | P. { mit p. } x = 1. }",
        /* Wertparameter ist nur lesbar */
        "F || (mit p | P) { x = 1. } Ausführen || () { }",
        /* auf Dateiebene nur Module und Typen */
        "g | P. mit g. Ausführen || () { }",
        /* Mehrfachbindung auf einen nur lesbaren Alias */
        "Z || () -> (G32; G32) { ergo 1; 2. } F || (mit p | P) { x; y = Z(). } Ausführen || () { }",
        /* per mit sichtbare Namen werden nicht weitergereicht */
        "#import »weiter.sss«. Ausführen || () { a |= Dreifach(1). }",
        /* auch die Fälle eines Typs nicht */
        "#import »farben.sss«. Ausführen || () { f | Farbe = Rot. }",
        /* abgebrochene Auswahl */
        "Ausführen || () { p | P. mit p/{",
    };

    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = spf_schöpfer(schöpfer->pspeicher, schöpfer->pspeicher, bs);
        char quelle[1024];
        snprintf(quelle, sizeof(quelle), "P || schablone { x | G32. y | G32. }\n%s", fälle[i]);
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(&lokal, "e2e/fehler.sss", quelle, 0);
        if (e.kompilierung_ok)
        {
            printf("  mit-Fehlerfall %d wurde nicht gemeldet: %s\n", i, fälle[i]);
        }
        TEST_ANNAHME_GL_G32(0, e.kompilierung_ok, "mit-Fehlerfall muss eine Diagnose liefern");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_einbettung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "einbettung.sss",
        "Position || schablone { x | G32. y | G32. }\n"
        "Entität || schablone { nummer | G32. mit ort | Position. }\n"
        "Kiste[T] || schablone { inhalt | T. }\n"
        "Spieler || schablone { rang | G32. mit basis | Entität. mit kiste | Kiste[G32]. }\n"
        "impl Entität {\n"
        "    Wert || (*ego) -> G32 { ergo ego/nummer. }\n"
        "    Doppelt || (*ego) -> G32 { ergo ego/Wert() * 2. }\n" /* statisch: Wert der Basis */
        "}\n"
        "impl Spieler { Wert || (*ego) -> G32 { ergo ego/basis/Wert() + 100. } }\n"
        "Lies || (e | *Entität) -> G32 { ergo e/nummer. }\n"
        "Setze || (p | *Position) { p/y = 20. }\n"
        "AlsBasis || (s | *Spieler) -> *Entität { ergo s. }\n"
        "Fern || schablone { mit e | Entität. }\n"
        "Durchreichen || (f | *Fern) -> *Position { ergo f. }\n" /* Umwandlung ohne vorherigen Feldzugriff */
        "Ausführen || () -> G32 {\n"
        "    s | Spieler = { /rang = 3; /nummer = 7; /x = 1; /inhalt = 5 }.\n"
        "    Setze(&s).\n"
        "    annahme(s/y == 20 ∧ s/basis/ort/y == 20 ∧ s/x == 1).\n"
        "    annahme(s/inhalt == 5 ∧ s/kiste/inhalt == 5).\n"
        "    annahme(s/Wert() == 107).\n"
        "    annahme(s/Doppelt() == 14).\n"
        "    annahme(Lies(&s) == 7).\n"
        "    b | *Entität = &s.\n"
        "    b/nummer = 8.\n"
        "    annahme(s/nummer == 8 ∧ AlsBasis(&s)/Wert() == 8).\n"
        "    b = AlsBasis(&s).\n"
        "    zeiger | *Spieler = &s.\n"
        "    zeiger/x = 9.\n"
        "    annahme(b/x == 9 ∧ zeiger/Wert() == 108).\n"
        "    t | Spieler = { /basis = { /nummer = 4 }; /x = 6 }.\n" /* gemischt, andere Felder null */
        "    annahme(t/nummer == 4 ∧ t/x == 6 ∧ t/y == 0 ∧ t/rang == 0).\n"
        "    {\n"
        "        mit zeiger.\n"
        "        inhalt = inhalt + y.\n"
        "        annahme(Doppelt() == 16 ∧ Wert() == 108).\n"
        "    }\n"
        "    ergo s/inhalt + s/rang.\n" /* 25 + 3 */
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Einbettung: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Einbettung: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(28, (g32)e.vm_ergebnis.rückgabe_ganz, "Einbettung muss 28 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_einbettung_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    static const char* fälle[] = {
        /* doppeltes Feld: eigenes und geerbtes */
        "S || schablone { x | G32. mit a | A. } Ausführen || () { }",
        /* doppeltes Feld aus zwei Basen */
        "B || schablone { x | G32. } S || schablone { mit a | A. mit b | B. } Ausführen || () { }",
        /* derselbe Basistyp zweimal, auch indirekt */
        "B || schablone { mit a | A. } S || schablone { mit b | B. mit c | A. } Ausführen || () { }",
        /* Einbettung ist nur als Wert einer Schablone möglich */
        "S || schablone { mit a | *A. } Ausführen || () { }",
        "S || schablone { mit a | G32. } Ausführen || () { }",
        /* Methode aus zwei Basen ohne eigene Methode */
        ("B || schablone { y | G32. } impl A { F || (*ego) { } } impl B { F || (*ego) { } } "
         "S || schablone { mit a | A. mit b | B. } Ausführen || () { }"),
        /* Feld kollidiert mit Methode der Basis */
        "impl A { F || (*ego) { } } S || schablone { F | G32. mit a | A. } Ausführen || () { }",
        /* Werte werden nicht umgewandelt */
        "S || schablone { mit a | A. } F || (a | A) { } Ausführen || () { s | S. F(s). }",
        /* *Basis wird nicht zu *Abgeleitet */
        "S || schablone { mit a | A. } F || (s | *S) { } Ausführen || () { a | A. F(&a). }",
        /* eingebettetes Feld doppelt initialisiert */
        "S || schablone { mit a | A. } Ausführen || () { v | A. s | S = { /a = v; /x = 1 }. }",
        "S || schablone { mit a | A. } Ausführen || () { s | S = { /a = { /x = 1 }; /x = 2 }. }",
    };

    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = spf_schöpfer(schöpfer->pspeicher, schöpfer->pspeicher, bis_bs());
        char quelle[1024];
        snprintf(quelle, sizeof(quelle), "A || schablone { x | G32. }\n%s", fälle[i]);
        QS_e2e_ergebnis_t e = qs_e2e_ausführen(&lokal, "einbettung_fehler.sss", quelle, 0);
        if (e.kompilierung_ok)
        {
            printf("  Einbettungs-Fehlerfall %d wurde nicht gemeldet: %s\n", i, fälle[i]);
        }
        TEST_ANNAHME_GL_G32(0, e.kompilierung_ok, "Einbettungs-Fehlerfall muss eine Diagnose liefern");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_text_bytes_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "text.sss",
        "S || schablone { n | Text. }\n"
        "Länge || (t | Text) -> N64 { ergo t/länge. }\n"
        "Erstes || (t | *Text) -> N8 { d |= t/daten. ergo d[0]. }\n"
        "Ausführen || () -> G32 {\n"
        "    t | Text = »Hallo«.\n"
        "    u | Text = »äb«.\n"
        "    s | S.\n"
        "    annahme(Länge(t) == 5 ∧ u/länge == 3 ∧ »«/länge == 0).\n"
        "    annahme(s/n/länge == 0 ∧ s/n == »«).\n" /* genullter Speicher ist der leere Text */
        "    d |= t/daten.\n"
        "    annahme(d[0] == 72 ∧ d[4] == 111 ∧ Erstes(&u) == 195).\n"
        "    summe | N64 = 0.\n"
        "    i | N64 = 0.\n"
        "    solange i < t/länge { summe = summe + N64(d[i]). i = i + 1. }\n"
        "    ergo G32(summe).\n" /* 72 + 97 + 108 + 108 + 111 */
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Text-Bytes: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Text-Bytes: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(496, (g32)e.vm_ergebnis.rückgabe_ganz, "Byte-Summe von »Hallo« muss 496 sein");

    QS_e2e_ergebnis_t f = qs_e2e_ausführen(schöpfer, "text_adresse.sss",
        "Ausführen || () { t | Text = »a«. z |= &t/länge. }\n", 0);
    TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, "Adresse von Text/länge muss ein Fehler sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_variadisch_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_isoliert(schöpfer, "variadisch.sss",
        "Summe || (werte | ..G32) -> G32 {\n"
        "    erg | G32 = 0.\n"
        "    i | N64 = 0.\n"
        "    solange i < werte/länge { erg = erg + werte[i]. i = i + 1. }\n"
        "    ergo erg.\n"
        "}\n"
        "Mit || (a | G32; b | G32 = 100; r | ..G32) -> G32 { ergo a + b + Summe(..r). }\n"
        "Anzahl || (werte | ..?T) -> N64 { ergo werte/länge. }\n"
        "Wert || vertrag { Hole || (*ego) -> G32. }\n"
        "impl Wert für G32 { Hole || (*ego) -> G32 { ergo *ego. } }\n"
        "S || schablone { a | G32. b | G32. }\n"
        "impl Wert für S { Hole || (*ego) -> G32 { ergo ego/a * ego/b. } }\n"
        "Gesamt || (teile | ..*dyn Wert) -> G32 {\n"
        "    erg | G32 = 0.\n"
        "    i | N64 = 0.\n"
        "    solange i < teile/länge { erg = erg + teile[i]/Hole(). i = i + 1. }\n"
        "    ergo erg.\n"
        "}\n"
        "Weiter || (teile | ..*dyn Wert) -> G32 { ergo Gesamt(..teile). }\n"
        "Sammler || vertrag { Nimm || (*ego; werte | ..G32) -> G32. }\n"
        "impl Sammler für S { Nimm || (*ego; werte | ..G32) -> G32 { ergo ego/a + Summe(..werte). } }\n"
        "ÜberSchranke || (s | *?T | Sammler) -> G32 { ergo s/Nimm(1; 2). }\n"
        "Ausführen || () -> G32 {\n"
        "    annahme(Summe() == 0 ∧ Summe(1; 2; 3) == 6).\n"
        "    annahme(Summe(Summe(1; 2); Summe(3; 4)) == 10).\n"
        "    annahme(Mit(1) == 101 ∧ Mit(1; 2) == 3 ∧ Mit(1; 2; 3; 4) == 10).\n"
        "    annahme(Anzahl(1; 2; 3) == 3).\n"
        "    feld | [2]G32.\n"
        "    feld[0] = 20.\n"
        "    feld[1] = 30.\n"
        "    annahme(Summe(..feld) == 50 ∧ Anzahl(..feld) == 2).\n"
        "    s | S = { /a = 3; /b = 4 }.\n"
        "    n | G32 = 5.\n"
        "    annahme(Gesamt() == 0).\n"
        "    annahme(Gesamt(n; s; &s; 1) == 30).\n"
        "    annahme(Weiter(n; s) == 17).\n"
        "    d | *dyn Sammler = &s.\n"
        "    annahme(d/Nimm(10; 20) == 33 ∧ d/Nimm() == 3).\n"
        "    annahme(s/Nimm(4) == 7 ∧ Sammler/Nimm(&s; 4; 5) == 12 ∧ ÜberSchranke(&s) == 6).\n"
        "    summe | G32 = 0.\n"
        "    für i | 0..=3 { summe = summe + Gesamt(i; i). }\n"
        "    ergo summe.\n"
        "}\n", SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Variadisch: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Variadisch: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(12, (g32)e.vm_ergebnis.rückgabe_ganz, "Variadisch: Summe in der Schleife muss 12 sein");

    const char* fehlerfälle[] = {
        "F || (r | ..G32; a | G32) {} Ausführen || () {}\n",
        "F || (r | ..G32 = 1) {} Ausführen || () {}\n",
        "F || (a, b | ..G32) {} Ausführen || () {}\n",
        "F || (r | ..G32) {} Ausführen || () { F(1; »x«). }\n",
        "F || (a | G32; r | ..G32) {} Ausführen || () { F(). }\n",
        "F || (a | G32) {} Ausführen || () { f | [1]G32. F(..f). }\n",
        "F || (r | ..G32) {} Ausführen || () { f | [1]G32. F(1; ..f). }\n",
        "V || vertrag { H || (*ego). } F || (r | ..*dyn V) {} Ausführen || () { F(1). }\n",
        "V || vertrag { H || (*ego; r | ..G32). } impl V für G32 { H || (*ego; r | []G32) {} } Ausführen || () {}\n",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehlerfälle) / sizeof(fehlerfälle[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_isoliert(schöpfer, "variadisch_fehler.sss", fehlerfälle[i], SPF_SICHERHEIT_DEBUG);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, fehlerfälle[i]);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_formatierung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_isoliert(schöpfer, "formatierung.sss",
        "#import \"std/ea.sss\". #import \"std/kern.sss\".\n"
        "P || schablone { x | G32. }\n"
        "impl Formatierbar für P\n"
        "{\n"
        "    Formatiere || (*ego; ziel | *dyn SchreiberQuelle; angabe | Formatangabe) -> Fehler\n"
        "    {\n"
        "        ergo ziel/Schreibe(»P({})«; ego/x).\n"
        "    }\n"
        "}\n"
        "Hülle || (format | Text; werte | ..*dyn Formatierbar) { AusgabeZeile(format; ..werte). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    AusgabeZeile(»{} {1} {0}|{{}}«; 1; 2).\n"
        "    AusgabeZeile(»|{:4}|{:<4}|{:^4}|{:04}|{:+}|«; 7; 7; 7; -7; 7).\n"
        "    AusgabeZeile(»|{:4}|{:>4}|{:·^5}|{:.1}|«; »ab«; »ab«; »ä«; »Öl«).\n"
        "    g8 | G8 = -1.\n"
        "    AusgabeZeile(»{:x} {:X} {:o} {:b} {:x}«; 255; 255; 8; 5; g8).\n"
        "    AusgabeZeile(»{} {:.2} {:7.1}|{}«; 0,5; 2,25; -1,5; wahr).\n"
        "    p | P = { /x = 3 }.\n"
        "    AusgabeZeile(»{}|{:>6}|«; p; p).\n"
        "    lok | Lokalisierung = { /dezimalzeichen = ».«; /tausendertrennzeichen = »'« }.\n"
        "    mit umgebung/lokalisierung = lok\n"
        "    {\n"
        "        AusgabeZeile(»{} {}«; 1234567; -1234,5).\n"
        "    }\n"
        "    puffer | [8]N8.\n"
        "    ziel | PufferSchreiber = PufferSchreiber/Neu(puffer).\n"
        "    voll | Fehler = ziel/SchreibeZeile(»{}«; 123456789).\n"
        "    ist_voll | G32 = 0.\n"
        "    weiche voll { /PufferVoll => { ist_voll = 1. } sonst => {} }\n"
        "    Hülle(»{}«; »Ende«).\n"
        "    ergo ist_voll.\n"
        "}\n", SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Formatierung: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Formatierung: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, (g32)e.vm_ergebnis.rückgabe_ganz, "Voller Puffer muss als EaFehler gemeldet werden");
    TEST_ANNAHME_TXTGL(
        "1 2 1|{}\n"
        "|   7|7   | 7  |-007|+7|\n"
        "|ab  |  ab|··ä··|Ö|\n"
        "ff FF 10 101 ff\n"
        "0,5 2,25    -1,5|wahr\n"
        "P(3)|  P(3)|\n"
        "1'234'567 -1'234.5\n"
        "Ende\n",
        e.ausgabe_text.daten, "Formatierung: unerwartete Ausgabe");

    const char* fehlerfälle[] = {
        "#import \"std/ea.sss\".\nAusführen || () { t | Text = »{}«. AusgabeZeile(t; 1). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { AusgabeZeile(»{}«). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { AusgabeZeile(»a«; 1). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { AusgabeZeile(»{«). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { AusgabeZeile(»{:x}«; »a«). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { AusgabeZeile(»{:.2}«; 1). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { AusgabeZeile(»{:+}«; wahr). }\n",
        "#import \"std/ea.sss\".\nAusführen || () { f | [1]*dyn Formatierbar. AusgabeZeile(»{}«; ..f). }\n",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehlerfälle) / sizeof(fehlerfälle[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_isoliert(schöpfer, "format_fehler.sss", fehlerfälle[i], SPF_SICHERHEIT_DEBUG);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, fehlerfälle[i]);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_zahlliterale_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    QS_e2e_ergebnis_t e = qs_e2e_isoliert(schöpfer, "zahlliterale.sss",
        "Ausführen || () -> G32 {\n"
        "    a | G64 = -9223372036854775807.\n"
        "    b | N64 = 18446744073709551615.\n"
        "    w |= 5000000000.\n"
        "    annahme(a < -9223372036854775806 ∧ b > 4294967296 ∧ b : 10000000000 == 1844674407).\n"
        "    annahme(w == 5000000000 ∧ w + w == 10000000000 ∧ w : 1000000000 == 5).\n"
        "    d | D64 = 100000000000000000000,0.\n"
        "    annahme(d : 10000000000,0 == 10000000000,0).\n"
        "    p | D64 = 3,141592653589793.\n"
        "    annahme((p - 3,141592653589) * 1000000000000,0 > 0,7).\n"
        "    k | G8 = -128.\n"
        "    g | G32 = -2147483648.\n"
        "    annahme(k < -127 ∧ g < -2147483647).\n"
        "    f | G32 = 16bFF000000.\n"
        "    m | G8 = 2b10000000.\n"
        "    annahme(f < 0 ∧ f == 16bFF000000 ∧ N32(f) == 4278190080 ∧ m == -128 ∧ m == 16b80).\n"
        "    ergo 7.\n"
        "}\n", SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Zahlliterale: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Zahlliterale: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(7, (g32)e.vm_ergebnis.rückgabe_ganz, "Zahlliterale: falsches Ergebnis");

    const char* fehlerfälle[] = {
        "Ausführen || () { a | N8 = 300. }\n",
        "Ausführen || () { b | G8 = 128. }\n",
        "Ausführen || () { c | G32 = 5000000000. }\n",
        "Ausführen || () { c | G32 = 16b100000000. }\n",
        "Ausführen || () { c | G8 = 16b100. }\n",
        "Ausführen || () { c | G128 = 170141183460469231731687303715884105728. }\n",
        "Ausführen || () { c | N128 = 340282366920938463463374607431768211456. }\n",
        "Ausführen || () { d | G64 = 18446744073709551615. }\n",
        "Ausführen || () { e | N64 = 18446744073709551616. }\n",
        "Ausführen || () { f | G32 = -2147483649. }\n",
        "Ausführen || () { g | G32 = 1. h |= g + 5000000000. }\n",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehlerfälle) / sizeof(fehlerfälle[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_isoliert(schöpfer, "zahl_fehler.sss", fehlerfälle[i], SPF_SICHERHEIT_DEBUG);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, fehlerfälle[i]);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_literaltyp_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    // Literale und Konstanten ohne Typ rechnen im Typ des Gegenübers, sonst im erwarteten (sss-o6g)
    QS_e2e_ergebnis_t e = qs_e2e_isoliert(schöpfer, "literaltyp.sss",
        "Bit || #import \"std/bit.sss\".\n"
        "K || 100000.\n"
        "ZEHN || 10.\n"
        "EINS || 1.\n"
        "VIER || 4.\n"
        "MINUS || -1.\n"
        "ZEHNTEL || 0,1.\n"
        "global_groß | G64 = 100000 * 100000.\n"
        "Durch || (a | G64) -> G64 { ergo a. }\n"
        "Groß || () -> G64 { ergo 100000 * 100000. }\n"
        "Ausführen || () -> G32 {\n"
        "    x | N32 = 3000000000.\n"
        "    annahme(0 < x ∧ x > 0 ∧ 2 < x ∧ K < x ∧ 4000000000 > x).\n"
        "    b | N8 = 250.\n"
        "    annahme(b +% 10 == 4 ∧ b +% ZEHN == 4 ∧ 10 +% b == 4).\n"
        "    a | G64 = 2147483647 + 1.\n"
        "    annahme(a == 2147483648).\n"
        "    annahme(Durch(100000 * 100000) == 10000000000 ∧ Groß() == 10000000000 ∧ global_groß == 10000000000).\n"
        "    z | G64 = 0. z = K * K.\n"
        "    annahme(z == 10000000000 ∧ Durch(K * K + 1) == 10000000001).\n"
        "    d | D64 = 1 : 4. f | D64 = EINS : VIER.\n"
        "    annahme(d == 0,25 ∧ f == 0,25).\n"
        "    s | G64 = Bit/SchiebeLinks(1; 40). n | N8 = 40. t | G64 = Bit/SchiebeLinks(1; n).\n"
        "    annahme(s == 1099511627776 ∧ t == s ∧ Bit/SchiebeLinks(1; n) == s).\n"
        "    annahme(Durch(Bit/SchiebeLinks(1; n)) == s ∧ Bit/SchiebeLinks(1; n) - 1 == s - 1).\n"
        "    annahme(Durch((Bit/SchiebeLinks(1; n) + 1) * 2) == 2 * s + 2).\n"
        "    annahme(s + Bit/SchiebeLinks(EINS; n) == 2 * s ∧ Bit/SchiebeRechts(Bit/SchiebeLinks(1; n); 3) * 8 == s).\n"
        "    tz | G64 = Bit/SchiebeLinks(1; n) - 1. tz += Bit/SchiebeLinks(1; n). klein | N8 = 3. acht | N8 = 8.\n"
        "    annahme(tz == 2 * s - 1 ∧ Bit/SchiebeLinks(1; klein) == acht).\n"
        "    u | N32 = MINUS.\n"
        "    annahme(u == 4294967295).\n"
        "    g | G32 = 2.\n"
        "    k1 |= g + 1,5. k2 |= 1,5 + g. k3 | D32 = g + 1,5.\n"
        "    annahme(k1 == 3,5 ∧ k2 == 3,5 ∧ k3 == 3,5 ∧ D64(g + 1,5) == 3,5 ∧ G32(g + 1,5) == 3).\n"
        "    p1 | D64 = g + 0,1. p2 | D64 = 0,1 + g. p3 | D64 = g + ZEHNTEL. p4 | D64 = (g + 0,1) + 0,2.\n"
        "    annahme(p1 == 2,1 ∧ p2 == 2,1 ∧ p3 == 2,1 ∧ p4 == 2,1 + 0,2).\n"
        "    groß_g | G64 = 1000000000. p5 | D64 = groß_g + 0,5. p6 | D64 = (5 % 3) + 0,1.\n"
        "    annahme(p5 == 1000000000,5 ∧ p6 == 2,1).\n"
        "    ergo 7.\n"
        "}\n", SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Literaltyp: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Literaltyp: Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(7, (g32)e.vm_ergebnis.rückgabe_ganz, "Literaltyp: falsches Ergebnis");

    // Läuft über, weil im schmalen Typ gerechnet wird
    const char* überläufe[] = {
        "Ausführen || () { x | N8 = 250. y | N8 = x + 10. }\n",
        "Ausführen || () { x | N8 = 250. annahme(x + 10 > 255). }\n",
        "ZEHN || 10.\nAusführen || () { x | N8 = 250. y |= x + ZEHN. }\n",
        "ZEHN || 10.\nAusführen || () { x | N8 = 250. x += ZEHN. }\n",
        // jedes Literal passt, erst das Produkt nicht
        "Ausführen || () { x | N8 = 1. y |= x + (100 * 3). }\n",
    };
    for (g32 i = 0; i < (g32)(sizeof(überläufe) / sizeof(überläufe[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_isoliert(schöpfer, "literal_überlauf.sss", überläufe[i], SPF_SICHERHEIT_DEBUG);
        TEST_ANNAHME_GL_G32(1, f.kompilierung_ok, überläufe[i]);
        TEST_ANNAHME_GL_G32(0, f.vm_ergebnis.erfolgreich, überläufe[i]);
    }

    const char* fehlerfälle[] = {
        "Ausführen || () { x | N8 = 1. y |= x + 300. }\n",
        "Ausführen || () { x | N8 = 1. annahme(x > -1). }\n",
        "K || 300.\nAusführen || () { a | N8 = K. }\n",
        "K || 300.\nAusführen || () { x | N8 = 1. y |= x + K. }\n",
        "M || -1.\nAusführen || () { x | N8 = 1. annahme(x > M). }\n",
        // Ganzzahl + Kommaliteral liefert eine Kommazahl und passt nicht still in G32 (sss-6u6)
        "Ausführen || () { x | G32 = 2. a | G32 = x + 1,5. }\n",
        "Ausführen || () { x | G32 = 2. a | G32 = 1,5 + x. }\n",
        "Ausführen || () { x | G32 = 2. x += 1,5. }\n",
        "K || 1,5.\nAusführen || () { x | G32 = 2. a | G32 = x + K. }\n",
        "Ausführen || () { a | G32 = 1 + 1,5. }\n",
        "Ausführen || () { x | G32 = 2. a | G32 = (x + 1,5) + 0,5. }\n",
    };
    for (g32 i = 0; i < (g32)(sizeof(fehlerfälle) / sizeof(fehlerfälle[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_isoliert(schöpfer, "literal_fehler.sss", fehlerfälle[i], SPF_SICHERHEIT_DEBUG);
        TEST_ANNAHME_GL_G32(0, f.kompilierung_ok, fehlerfälle[i]);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_128_bit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* programm =
        "#import \"std/ea.sss\".\n"
        "Misch || (a | N64; b | N128; c | N64; d | G128) -> (summe | G128; produkt | N128)\n"
        "{\n"
        "    ergo d + G128(b) + G128(a) + G128(c); b : 2 * 2.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    eins | N128 = 1.\n"
        "    x | N128 = eins.\n"
        "    für i | 1..=100 { x = x + x. }\n"
        "    y | G128 = 0 - G128(x).\n"
        "    annahme(x > 18446744073709551615 ∧ y < 0 ∧ y : 1024 < -1).\n"
        "    s; p |= Misch(1; x; 2; y).\n"
        "    annahme(s == 3 ∧ p == 0 + p).\n"
        "    AusgabeZeile(»{} {}«; x; y).\n"
        "    AusgabeZeile(»{} {:x}«; x : 3 * 3 + x % 3; x - 1).\n"
        "    g | G128 = 1.\n"
        "    für i | 1..=126 { g = g * 2. }\n"
        "    groß | G128 = g - 1 + g.\n"
        "    AusgabeZeile(»{} {}«; groß; 0 - groß - 1).\n"
        "    AusgabeZeile(»{} {} {} {:x}«; N64/MAX; N128(N64/MAX) + 1; N128(100000000000000000000); N128(N64/MAX) + 1).\n"
        "    a | N128 = 340282366920938463463374607431768211455.\n"
        "    b | G128 = -170141183460469231731687303715884105728.\n"
        "    c | N128 = #! N128(18446744073709551615) * N128(4).\n"
        "    annahme(a : 18446744073709551616 == 18446744073709551615 ∧ b < 0 ∧ c == 73786976294838206460).\n"
        "    d | D64 = D64(x).\n"
        "    annahme(N128(d) == x).\n"
        "    ergo G32(x : 1000000000000000000 : 1000000000000).\n"
        "}\n";
    const SPF_sicherheits_modus_e modi[] = { SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL };
    for (g32 m = 0; m < 2; ++m)
    {
        QS_e2e_ergebnis_t e = qs_e2e_isoliert(schöpfer, "ganz128.sss", programm, modi[m]);
        TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "128 Bit: Kompilierung fehlgeschlagen");
        TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "128 Bit: Ausführung fehlgeschlagen");
        TEST_ANNAHME_GL_G32(1, (g32)e.vm_ergebnis.rückgabe_ganz, "128 Bit: 2^100 : 10^30 muss 1 sein");
        TEST_ANNAHME_TXTGL(
        "1267650600228229401496703205376 -1267650600228229401496703205376\n"
        "1267650600228229401496703205376 fffffffffffffffffffffffff\n"
        "170141183460469231731687303715884105727 -170141183460469231731687303715884105728\n"
        "18446744073709551615 18446744073709551616 100000000000000000000 10000000000000000\n",
            e.ausgabe_text.daten, "128 Bit: unerwartete Ausgabe");
    }

    const char* fallen[] = {
        "Ausführen || () { a | N128 = 0. a = a - 1. }\n",
        "Ausführen || () { a | G128 = 1. für i | 1..=130 { a = a * 2. } }\n",
        "Ausführen || () { a | N128 = 1. b | N128 = 0. c |= a : b. }\n",
    };
    for (g32 i = 0; i < (g32)(sizeof(fallen) / sizeof(fallen[0])); ++i)
    {
        QS_e2e_ergebnis_t f = qs_e2e_isoliert(schöpfer, "ganz128_falle.sss", fallen[i], SPF_SICHERHEIT_DEBUG);
        TEST_ANNAHME_GL_G32(1, f.kompilierung_ok, fallen[i]);
        TEST_ANNAHME_GL_G32(0, f.vm_ergebnis.erfolgreich, fallen[i]);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_debug_ausgabe_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* programm =
        "#import \"std/ea.sss\".\n"
        "Leer || schablone {}\n"
        "Punkt || schablone { x | G32. y | D64. }\n"
        "Basis || schablone { id | G32. }\n"
        "Spieler || schablone { mit basis | Basis. name | Text. leer | Einheit. }\n"
        "Status || variante(N8) { Ok = 0. Fehler = 7. }\n"
        "Form || variante {\n"
        "    Nichts.\n"
        "    Kreis | D32.\n"
        "    Paar | (G32; D64).\n"
        "    Rechteck | { breite | D64. höhe | D64. }.\n"
        "}\n"
        "Opt[T] || variante { Nichts. Etwas | T. }\n"
        "Zähler || vertrag { Stand || (*ego) -> G32. }\n"
        "impl Zähler für Punkt { Stand || (*ego) -> G32 { ergo ego/x. } }\n"
        "Verdopple || (x | G32) -> G32 { ergo x * 2. }\n"
        "Nix || () {}\n"
        "MachePunkt || () -> Punkt { #ausgabe »innen« ergo { /x = 1; /y = 2,5 }. }\n"
        "Ausführen || () -> G32 {\n"
        "    #ausgabe 42\n"
        "    #ausgabe -7\n"
        "    g128 | G128 = -170141183460469231731687303715884105727.\n"
        "    #ausgabe g128\n"
        "    f32 | D32 = 3,14.\n"
        "    d64_g | D64 = 2,0.\n"
        "    d64_n | D64 = 0,0.\n"
        "    d64_mn | D64 = -0,0.\n"
        "    #ausgabe f32\n"
        "    #ausgabe d64_g\n"
        "    #ausgabe d64_n\n"
        "    #ausgabe d64_mn\n"
        "    groß_d | D64 = 10000000000,0 * 10000000000,0.\n"
        "    klein_d | D64 = 1,0 : 10000000,0.\n"
        "    #ausgabe groß_d\n"
        "    #ausgabe klein_d\n"
        "    unend | D64 = groß_d.\n"
        "    für i | 1..=5 { unend = unend * unend. }\n"
        "    #ausgabe unend - unend\n"
        "    #ausgabe unend\n"
        "    #ausgabe -unend\n"
        "    #ausgabe wahr\n"
        "    #ausgabe unwahr\n"
        "    #ausgabe nichts\n"
        "    #ausgabe Nix()\n"
        "    #ausgabe »«\n"
        "    #ausgabe »Hallo\\nWelt\\t\\\\\\rEnde«\n"
        "    l | Leer.\n"
        "    #ausgabe l\n"
        "    p | Punkt = { /x = 1; /y = 2,5 }.\n"
        "    #ausgabe p\n"
        "    kp | Punkt = p.\n"
        "    #ausgabe kp\n"
        "    sp | Spieler = { /id = 9; /name = »Äpfel« }.\n"
        "    #ausgabe sp\n"
        "    feld | [3]G32 = { 10; 20; 30 }.\n"
        "    #ausgabe feld\n"
        "    sicht | []G32 = { /daten = feld/daten + 1; /länge = 2 }.\n"
        "    #ausgabe sicht\n"
        "    leer_sicht | []G32.\n"
        "    #ausgabe leer_sicht\n"
        "    #ausgabe Status/Ok\n"
        "    #ausgabe Status/Fehler\n"
        "    f1 | Form = Form/Nichts.\n"
        "    f2 | Form = Form/Kreis(2,5).\n"
        "    f3 | Form = Form/Paar(3; 4,0).\n"
        "    f4 | Form = Form/Rechteck { /breite = 3,0; /höhe = 4,5 }.\n"
        "    #ausgabe f1\n"
        "    #ausgabe f2\n"
        "    #ausgabe f3\n"
        "    #ausgabe f4\n"
        "    z | G32 = 99.\n"
        "    o1 | Opt[*G32] = Opt[*G32]/Nichts.\n"
        "    o2 | Opt[*G32] = Opt[*G32]/Etwas(&z).\n"
        "    #ausgabe o1\n"
        "    #ausgabe o2\n"
        "    og | Opt[G32] = Opt[G32]/Etwas(7).\n"
        "    #ausgabe og\n"
        "    #ausgabe &p\n"
        "    mz | [*]G32 = feld/daten.\n"
        "    mz_null | [*]G32 = undefiniert.\n"
        "    #ausgabe mz\n"
        "    #ausgabe mz_null\n"
        "    dz | *dyn Zähler = &p.\n"
        "    dz_null | *dyn Zähler = undefiniert.\n"
        "    #ausgabe dz\n"
        "    #ausgabe dz_null\n"
        "    rf | (G32) -> G32 = Verdopple.\n"
        "    rf_leer | (G32) -> G32 = undefiniert.\n"
        "    #ausgabe rf\n"
        "    #ausgabe rf_leer\n"
        "    or1 | Opt[(G32) -> G32] = /Etwas(Verdopple).\n"
        "    #ausgabe or1\n"
        "    #ausgabe MachePunkt()\n"
        "    us | Lokalisierung = { /dezimalzeichen = ».«; /tausendertrennzeichen = »,« }.\n"
        "    mit umgebung/lokalisierung = us {\n"
        "        q | Punkt = { /x = 1000; /y = 2,5 }.\n"
        "        #ausgabe q\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n";

    QS_e2e_ergebnis_t e = qs_e2e_isoliert(schöpfer, "debug_ausgabe.sss", programm, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "Debug-Ausgabe: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "Debug-Ausgabe: Ausführung fehlgeschlagen");

    const char* erwartet =
        "42\n"
        "-7\n"
        "-170141183460469231731687303715884105727\n"
        "3,14\n"
        "2,0\n"
        "0,0\n"
        "-0,0\n"
        "1,0e20\n"
        "1,0e-7\n"
        "NaN\n"
        "inf\n"
        "-inf\n"
        "wahr\n"
        "unwahr\n"
        "nichts\n"
        "nichts\n"
        "»«\n"
        "»Hallo\\nWelt\\t\\\\\\rEnde«\n"
        "{}\n"
        "{ /x = 1; /y = 2,5 }\n"
        "{ /x = 1; /y = 2,5 }\n"
        "{ /basis = { /id = 9 }; /name = »Äpfel«; /leer = nichts }\n"
        "{ 10; 20; 30 }\n"
        "{ 20; 30 }\n"
        "{}\n"
        "/Ok\n"
        "/Fehler\n"
        "/Nichts\n"
        "/Kreis(2,5)\n"
        "/Paar(3; 4,0)\n"
        "/Rechteck { /breite = 3,0; /höhe = 4,5 }\n"
        "/Nichts\n"
        "/Etwas(&99)\n"
        "/Etwas(7)\n"
        "&{ /x = 1; /y = 2,5 }\n"
        "<Mehrfachzeiger>\n"
        "<Mehrfachzeiger null>\n"
        "<dyn Zähler>\n"
        "<dyn Zähler null>\n"
        "<Routine>\n"
        "<Routine leer>\n"
        "/Etwas(<Routine>)\n"
        "»innen«\n"
        "{ /x = 1; /y = 2,5 }\n"
        "{ /x = 1000; /y = 2,5 }\n";
    TEST_ANNAHME_TXTGL((char*)erwartet, e.ausgabe_text.daten, "Debug-Ausgabe: unerwartete Ausgabe");

    // Zyklischer Zeiger darf nicht endlos laufen, sondern bricht am Tiefenlimit mit `&…` ab
    const char* zyklus =
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Knoten || schablone { wert | G32. nächster | Option[*Knoten]. }\n"
        "KnotenHilfe || (x | Option[*Knoten]) {}\n"
        "Ausführen || () -> G32 {\n"
        "    k | Knoten = { /wert = 1; /nächster = /Nichts }.\n"
        "    k/nächster = /Etwas(&k).\n"
        "    #ausgabe k\n"
        "    ergo 0.\n"
        "}\n";
    QS_e2e_ergebnis_t ez = qs_e2e_isoliert(schöpfer, "debug_zyklus.sss", zyklus, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, ez.kompilierung_ok, "Zyklus-Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, ez.vm_ergebnis.erfolgreich, "Zyklus-Ausführung fehlgeschlagen");
    TEST_ANNAHME(strstr(ez.ausgabe_text.daten, "{ /wert = 1; /nächster = /Etwas(&{ /wert = 1;") != NULL,
        "Zyklus-Ausgabe muss Struktur zeigen");
    TEST_ANNAHME(strstr(ez.ausgabe_text.daten, "&…") != NULL,
        "Zyklus-Ausgabe muss am Tiefenlimit mit &… abbrechen");

    // Ein fester Bool-Wert ist auch in der Ausgabe ein Bool, an Routinen und Methoden (sss-vf2y)
    QS_e2e_ergebnis_t fest = qs_e2e_ausführen(schöpfer, "ausgabe_fester_bool.sss",
        "K || schablone { x | G32. }\nimpl K { Zeig || (*ego; ?offen | Bool) { #ausgabe offen } }\n"
        "A || (?ja | Bool) { #ausgabe ja\n b |= ja. #ausgabe b\n #ausgabe ¬ja\n }\n"
        "Ausführen || () -> G32 {\n"
        "    A(wahr). A(unwahr).\n"
        "    k | K = { /x = 1 }.\n"
        "    k/Zeig(wahr).\n"
        "    ergo 0.\n"
        "}\n",
        0);
    TEST_ANNAHME_GL_G32(1, fest.kompilierung_ok, "Fester Bool-Wert: Kompilierung fehlgeschlagen");
    TEST_ANNAHME(bis_text_ist_gleich(fest.ausgabe_text, bis_text("wahr\nwahr\nunwahr\nunwahr\nunwahr\nwahr\nwahr\n")),
        "Feste Bool-Werte erscheinen als wahr und unwahr");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_h1_speicher_intrinsics_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G64 {\n"
        "    a | [16]N8.\n"
        "    b | [16]N8.\n"
        "    SpeicherSetzen(a/daten; 42; 16).\n"
        "    annahme(a[0] == 42 ∧ a[15] == 42).\n"
        "    SpeicherKopieren(b/daten; a/daten; 16).\n"
        "    annahme(SpeicherVergleichen(a/daten; b/daten; 16) == 0).\n"
        "    b[7] = 50.\n"
        "    annahme(SpeicherVergleichen(a/daten; b/daten; 16) == -1).\n"
        "    annahme(SpeicherVergleichen(b/daten; a/daten; 16) == 1).\n"
        "    annahme(SpeicherVergleichen(a/daten; b/daten; 0) == 0).\n"
        "    ## Überlappendes Verschieben vorwärts und rückwärts\n"
        "    c | [8]N8 = { 1; 2; 3; 4; 5; 6; 7; 8 }.\n"
        "    SpeicherVerschieben(c/daten + 2; c/daten; 5).\n"
        "    annahme(c[2] == 1 ∧ c[3] == 2 ∧ c[4] == 3 ∧ c[5] == 4 ∧ c[6] == 5).\n"
        "    SpeicherVerschieben(c/daten; c/daten + 2; 5).\n"
        "    annahme(c[0] == 1 ∧ c[1] == 2 ∧ c[2] == 3 ∧ c[3] == 4 ∧ c[4] == 5).\n"
        "    ergo G64(c[0] + c[4] + a[10]).\n"
        "}\n";
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "h1_speicher_intrinsics.sss", quelle, 1000000);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "H1 Speicher-Intrinsics Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "H1 Speicher-Intrinsics Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(48, (g32)e.vm_ergebnis.rückgabe_ganz, "H1 Ergebnis muss 1 + 5 + 42 = 48 sein");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_h2_mit_index_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "Punkt || schablone { x | G32. y | G32. }\n"
        "PaarListe || schablone { daten | [4]Punkt. }\n"
        "impl Kern/MitIndex[N64] für PaarListe {\n"
        "    Element || typ = Punkt.\n"
        "    Index || (*ego; schlüssel | N64) -> *Punkt {\n"
        "        ergo &ego/daten[schlüssel].\n"
        "    }\n"
        "}\n"
        "Wörterbuch || schablone { a | G32. b | G32. }\n"
        "impl Kern/MitIndex[Text] für Wörterbuch {\n"
        "    Element || typ = G32.\n"
        "    Index || (*ego; schlüssel | Text) -> *G32 {\n"
        "        wenn schlüssel == »eins« { ergo &ego/a. }\n"
        "        ergo &ego/b.\n"
        "    }\n"
        "}\n"
        "Erhöhe || (p | *PaarListe) {\n"
        "    p[1]/x += 10.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    pl | PaarListe.\n"
        "    pl[0] = { /x = 3; /y = 4 }.\n"
        "    pl[1] = { /x = 5; /y = 6 }.\n"
        "    pl[0]/y += 2.\n"
        "    z | *Punkt = &pl[0].\n"
        "    z/x += 1.\n"
        "    Erhöhe(&pl).\n"
        "    wb | Wörterbuch = { /a = 100; /b = 200 }.\n"
        "    wb[»eins«] += 7.\n"
        "    ergo pl[0]/x + pl[0]/y + pl[1]/x + wb[»eins«] + wb[»zwei«].\n"
        "}\n";
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "h2_mit_index.sss", quelle, 1000000);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "H2 MitIndex Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "H2 MitIndex Ausführung fehlgeschlagen");
    // 4 + 6 + 15 + 107 + 200 = 332
    TEST_ANNAHME_GL_G32(332, (g32)e.vm_ergebnis.rückgabe_ganz, "H2 MitIndex Ergebnis muss 332 sein");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_h3_iterator_für_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "Zähler || schablone { aktuell | G32. ende | G32. }\n"
        "impl Kern/Iterator für Zähler {\n"
        "    Element || typ = G32.\n"
        "    Nächstes || (*ego) -> Kern/Option[G32] {\n"
        "        wenn ego/aktuell >= ego/ende { ergo /Nichts. }\n"
        "        w | G32 = ego/aktuell.\n"
        "        ego/aktuell += 1.\n"
        "        ergo /Etwas(w).\n"
        "    }\n"
        "}\n"
        "Bereich || schablone { von | G32. bis | G32. }\n"
        "impl Kern/MitIteration für Bereich {\n"
        "    Iter || typ = Zähler.\n"
        "    Iterator || (*ego) -> Zähler {\n"
        "        ergo { /aktuell = ego/von; /ende = ego/bis }.\n"
        "    }\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    sum | G32 = 0.\n"
        "    ## 1. Direkter Iterator mit weiter und raus\n"
        "    it | Zähler = { /aktuell = 1; /ende = 10 }.\n"
        "    für x | it {\n"
        "        wenn x == 3 { weiter. }\n"
        "        wenn x == 6 { raus. }\n"
        "        sum += x.\n" // 1+2+4+5 = 12
        "    }\n"
        "    ## 2. MitIteration + implizites `es`\n"
        "    b | Bereich = { /von = 10; /bis = 14 }.\n"
        "    für b { sum += es. }\n" // + 10+11+12+13 = +46 => 58
        "    ## 3. Über Zeiger auf MitIteration\n"
        "    pb | *Bereich = &b.\n"
        "    für y | pb { sum += y. }\n" // + 46 => 104
        "    ## 4. Lange Schleife (prüft konstanten Stapelverbrauch)\n"
        "    lang | Bereich = { /von = 0; /bis = 500 }.\n"
        "    anz | G32 = 0.\n"
        "    für lang { anz += 1. }\n"
        "    annahme(anz == 500).\n"
        "    ergo sum.\n"
        "}\n";
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "h3_iterator_fuer.sss", quelle, 1000000);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "H3 Iterator für Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "H3 Iterator für Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(104, (g32)e.vm_ergebnis.rückgabe_ganz, "H3 Ergebnis muss 104 sein");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_h5_oder_ergo_erweitert_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "KleinFehler || variante(N8) { KeinFehler. ZuKlein. ZuGroß. }\n"
        "GroßFehler  || variante { KeinFehler. AusKlein | KleinFehler. Sonstiges | G32. }\n"
        "impl Kern/Aus[KleinFehler] für GroßFehler {\n"
        "    Wandle || (quelle | KleinFehler) -> GroßFehler {\n"
        "        ergo /AusKlein(quelle).\n"
        "    }\n"
        "}\n"
        "PrüfeKlein || (x | G32) -> (wert | G32 = 0; fehler | KleinFehler = /KeinFehler) {\n"
        "    wenn x < 0 { ergo fehler = /ZuKlein. }\n"
        "    wenn x > 100 { ergo fehler = /ZuGroß. }\n"
        "    ergo x * 2.\n"
        "}\n"
        "Verarbeite || (x | G32; zähler | *G32) -> (erg | G32 = 0; fehler | GroßFehler = /KeinFehler) {\n"
        "    final { *zähler += 1. }\n"
        "    ## Automatische Umwandlung KleinFehler -> GroßFehler per impl Aus[KleinFehler]\n"
        "    v |= PrüfeKlein(x) oder_ergo.\n"
        "    ## oder_ergo auf beliebigem Ausdruck (Variable statt direktem Aufruf)\n"
        "    einzel | KleinFehler = /KeinFehler.\n"
        "    wenn x == 50 { einzel = /ZuGroß. }\n"
        "    einzel oder_ergo.\n"
        "    ergo v + 1.\n"
        "}\n"
        "FindePositiv || (x | G32) -> Kern/Option[G32] {\n"
        "    wenn x <= 0 { ergo /Nichts. }\n"
        "    ergo /Etwas(x * 3).\n"
        "}\n"
        "DoppeltOption || (a | G32; b | G32) -> Kern/Option[G32] {\n"
        "    x |= FindePositiv(a) oder_ergo.\n"
        "    opt | Kern/Option[G32] = FindePositiv(b).\n"
        "    y |= opt oder_ergo.\n"
        "    ergo /Etwas(x + y).\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    z | G32 = 0.\n"
        "    r1; f1 |= Verarbeite(10; &z).\n"
        "    annahme(r1 == 21 ∧ z == 1).\n"
        "    weiche f1 { /KeinFehler => {} sonst => { unerreichbar. } }\n"
        "    r2; f2 |= Verarbeite(-5; &z).\n"
        "    annahme(r2 == 0 ∧ z == 2).\n"
        "    weiche f2 { /AusKlein(/ZuKlein) => {} sonst => { unerreichbar. } }\n"
        "    r3; f3 |= Verarbeite(50; &z).\n"
        "    annahme(r3 == 0 ∧ z == 3).\n"
        "    weiche f3 { /AusKlein(/ZuGroß) => {} sonst => { unerreichbar. } }\n"
        "    o1 |= DoppeltOption(4; 5).\n"
        "    o2 |= DoppeltOption(4; -1).\n"
        "    sum | G32 = 0.\n"
        "    weiche o1 { /Etwas(w) => { sum += w. } /Nichts => { unerreichbar. } }\n"
        "    weiche o2 { /Nichts => { sum += 100. } /Etwas(*) => { unerreichbar. } }\n"
        "    ergo sum + r1.\n" // (12+15) + 100 + 21 = 148
        "}\n";
    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "h5_oder_ergo.sss", quelle, 1000000);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "H5 oder_ergo Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "H5 oder_ergo Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(148, (g32)e.vm_ergebnis.rückgabe_ganz, "H5 oder_ergo Ergebnis muss 148 sein");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_stdlib_stufe1_kern_speicher_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "#import \"std/ea.sss\".\n"
        "Punkt || schablone { x | G64. y | G64. }\n"
        "impl Kern/MitStreuung für Punkt {\n"
        "    Streue || (*ego; s | *Kern/Streuer) {\n"
        "        s/SchreibeG64(ego/x).\n"
        "        s/SchreibeG64(ego/y).\n"
        "    }\n"
        "}\n"
        "KombiArbeit || () -> (erg | G64 = 0; fehler | Fehler = /KeinFehler) {\n"
        "    ## Typisierte Allokation über Standard-Haldenwirt + oder_ergo über Speicher & EA hinweg\n"
        "    feld |= FeldAnfordern(G64; 4) oder_ergo.\n"
        "    feld[0] = 10. feld[1] = 20. feld[2] = 30. feld[3] = 40.\n"
        "    feld = FeldAnpassen(feld; 6) oder_ergo.\n"
        "    annahme(feld/länge == 6 ∧ feld[3] == 40 ∧ feld[4] == 0 ∧ feld[5] == 0).\n"
        "    feld[4] = 50. feld[5] = 60.\n"
        "    kopie |= Dupliziere(feld) oder_ergo.\n"
        "    final FeldFreigeben(kopie).\n"
        "    final FeldFreigeben(feld).\n"
        "    ## Einzelwert-Allokation\n"
        "    p_opt |= Anfordern(Punkt) oder_ergo.\n"
        "    weiche p_opt {\n"
        "        /Nichts => { unerreichbar. }\n"
        "        /Etwas(p) => {\n"
        "            final Freigeben(p).\n"
        "            p/x = 7. p/y = 8.\n"
        "            ## Gemeinsamer Kern/Fehler mit std/ea.sss im selben oder_ergo!\n"
        "            ziel_buf | [32]N8.\n"
        "            ps |= PufferSchreiber/Neu(ziel_buf).\n"
        "            ps/Schreibe(»{}«; p/x + p/y) oder_ergo.\n"
        "            ergo kopie[0] + kopie[5] + p/x + p/y.\n" // 10 + 60 + 7 + 8 = 85
        "        }\n"
        "    }\n"
        "}\n"
        "Ausführen || () -> G64 {\n"
        "    ## 1. Kern-Hilfen & Streuer\n"
        "    a | G32 = 3. b | G32 = 9.\n"
        "    Kern/Tausche(&a; &b).\n"
        "    annahme(a == 9 ∧ b == 3).\n"
        "    annahme(Kern/Min(a; b) == 3 ∧ Kern/Max(a; b) == 9 ∧ Kern/Begrenze(15; 0; 10) == 10).\n"
        "    s1 |= Kern/Streuer/Neu(). s2 |= Kern/Streuer/Neu().\n"
        "    p1 | Punkt = { /x = 1; /y = 2 }. p2 | Punkt = { /x = 1; /y = 2 }.\n"
        "    p1/Streue(&s1). p2/Streue(&s2).\n"
        "    h1 |= s1/Ergebnis(). h2 |= s2/Ergebnis().\n"
        "    annahme(h1 == h2 ∧ h1 != 0).\n"
        "    ## 2. TypGröße & TypAusrichtung\n"
        "    annahme(TypGröße(Punkt) == 16 ∧ TypAusrichtung(Punkt) == 8).\n"
        "    ## 3. Arenawirt Marke & ZurückAuf\n"
        "    aroh | [128]N8.\n"
        "    arena |= Arenawirt/Neu(aroh).\n"
        "    m |= arena/Marke().\n"
        "    b1; f1 |= AnfordernBytes(16; &arena).\n"
        "    bel1 |= arena/Belegt().\n"
        "    annahme(f1 == Fehler/KeinFehler ∧ bel1 >= 16).\n"
        "    arena/ZurückAuf(m).\n"
        "    bel2 |= arena/Belegt().\n"
        "    annahme(bel2 == 0).\n"
        "    ## 4. Haldenwirt mit Prüfwirt (leckfrei)\n"
        "    halde | Haldenwirt = { /belegt = 0 }.\n"
        "    prüf |= Prüfwirt/Neu(&halde).\n"
        "    erg | G64 = 0.\n"
        "    mit umgebung/speicherwirt = &prüf {\n"
        "        w; fe |= KombiArbeit().\n"
        "        annahme(fe == Fehler/KeinFehler).\n"
        "        erg = w.\n"
        "    }\n"
        "    befund |= prüf/Prüfen().\n"
        "    annahme(befund == Prüfergebnis/InOrdnung ∧ halde/belegt == 0).\n"
        "    ergo erg.\n"
        "}\n";

    BIS_speicher_t eigener = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&eigener, &eigener, schöpfer->bs);
    SPF_diagnostik_t* diag = spf_diagnostik(&eigener);
    SPF_lexer_t* lexer = spf_lexer(&eigener, bis_text("stdlib_stufe1.sss"), bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&lokal, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(&lokal, bis_text("stdlib_stufe1.sss"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    SEM_zone_t* system = spf_sem_zone(&eigener, bis_text("system"), NULL);
    sem_system_zone_init(&eigener, system);
    SEM_zone_t* global = spf_sem_zone(&eigener, bis_text("global"), system);
    SEM_t* sem = sem_neu(&eigener, asb, system, global);
    sem_starten(&lokal, sem, true);
    spf_diagnostik_übernehmen(&eigener, diag, &lexer->diagnostik);
    spf_diagnostik_übernehmen(&eigener, diag, &syntax->diagnostik);
    spf_diagnostik_übernehmen(&eigener, diag, sem->diagnostik);
    TEST_ANNAHME(!spf_diagnostik_hat_abbruchgrund(*diag), "Stufe 1 Kompilierung fehlgeschlagen");

    SPF_senker_t* senker = spf_senker_erstellen(&eigener);
    spf_senker_init(&eigener, senker, &lokal, asb, sem);
    senker->sicherheits_modus = SPF_SICHERHEIT_DEBUG;
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(&eigener, modul, diag);
    TEST_ANNAHME_IST_NICHT_NULL(artefakt, "Stufe 1 VM-Übersetzung fehlgeschlagen");
    SPF_fremd_t* fremd = spf_fremd_erstellen(&eigener);
    SPF_backend_optionen_t vm_opt = { .max_schritte = 1000000, .fremd = fremd };
    SPF_backend_ergebnis_t vm_erg = vm.Ausführen(&eigener, artefakt, bis_text("Ausführen"), vm_opt);
    spf_fremd_freigeben(fremd);
    TEST_ANNAHME(vm_erg.erfolgreich, "Stufe 1 Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(85, (g32)vm_erg.rückgabe_ganz, "Stufe 1 Ergebnis muss 85 sein");
    bis_speicher_arena_zerstören(&eigener);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_mit_block_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    const char* quelle =
        "Kern || #import \"std/kern.sss\".\n"
        "mit Kern.\n"
        "#umgebung tiefe | G32 = 0.\n"
        "\n"
        "Spur || schablone\n"
        "{\n"
        "    werte  | [64]G32.\n"
        "    anzahl | G32.\n"
        "}\n"
        "impl Spur\n"
        "{\n"
        "    Merke || (*ego; w | G32)\n"
        "    {\n"
        "        ego/werte[ego/anzahl] = w.\n"
        "        ego/anzahl += 1.\n"
        "    }\n"
        "}\n"
        "\n"
        "## Standard-Rahmen (Wert)\n"
        "Rahmen || schablone\n"
        "{\n"
        "    spur | *Spur.\n"
        "    id   | G32.\n"
        "}\n"
        "impl MitRahmen für Rahmen\n"
        "{\n"
        "    Beende || (*ego)\n"
        "    {\n"
        "        ego/spur/Merke(-ego/id).\n"
        "    }\n"
        "}\n"
        "impl Rahmen\n"
        "{\n"
        "    Schritt || (*ego; delta | G32)\n"
        "    {\n"
        "        ego/id += delta.\n"
        "        ego/spur/Merke(ego/id).\n"
        "    }\n"
        "}\n"
        "\n"
        "## Größenloser Rahmen\n"
        "leer_beendet | G32 = 0.\n"
        "LeerRahmen || schablone { }\n"
        "impl MitRahmen für LeerRahmen\n"
        "{\n"
        "    Beende || (*ego)\n"
        "    {\n"
        "        leer_beendet += 1.\n"
        "    }\n"
        "}\n"
        "\n"
        "## Generischer Rahmen\n"
        "GenRahmen[T] || schablone\n"
        "{\n"
        "    spur | *Spur.\n"
        "    wert | T.\n"
        "}\n"
        "impl[T] MitRahmen für GenRahmen[T]\n"
        "{\n"
        "    Beende || (*ego)\n"
        "    {\n"
        "        ego/spur/Merke(999).\n"
        "    }\n"
        "}\n"
        "\n"
        "## UI-ähnliche Schablone für Zusammenspiel mit `mit ui.`\n"
        "Ui || schablone\n"
        "{\n"
        "    spur | *Spur.\n"
        "}\n"
        "impl Ui\n"
        "{\n"
        "    Spalte || (*ego; id | G32) -> Rahmen\n"
        "    {\n"
        "        ego/spur/Merke(id).\n"
        "        ergo { /spur = ego/spur; /id = id }.\n"
        "    }\n"
        "    Dialog || (*ego; offen | Bool; id | G32) -> Option[Rahmen]\n"
        "    {\n"
        "        wenn ¬offen { ergo /Nichts. }\n"
        "        ego/spur/Merke(id).\n"
        "        ergo /Etwas({ /spur = ego/spur; /id = id }).\n"
        "    }\n"
        "}\n"
        "\n"
        "Öffne || (s | *Spur; id | G32) -> Rahmen\n"
        "{\n"
        "    s/Merke(id).\n"
        "    ergo { /spur = s; /id = id }.\n"
        "}\n"
        "\n"
        "FrühesErgo || (s | *Spur) -> G32\n"
        "{\n"
        "    mit Öffne(s; 10)\n"
        "    {\n"
        "        mit r |= Öffne(s; 20)\n"
        "        {\n"
        "            ergo r/id + 5.\n"
        "        }\n"
        "    }\n"
        "}\n"
        "\n"
        "Fallbar || (s | *Spur; fehler | Bool) -> (G32; Fehler)\n"
        "{\n"
        "    mit Öffne(s; 30)\n"
        "    {\n"
        "        wenn fehler { ergo 0; Fehler/NichtGefunden. }\n"
        "        ergo 7; Fehler/KeinFehler.\n"
        "    }\n"
        "}\n"
        "\n"
        "MitOderErgo || (s | *Spur; fehler | Bool) -> (G32; Fehler)\n"
        "{\n"
        "    mit Öffne(s; 40)\n"
        "    {\n"
        "        w |= Fallbar(s; fehler) oder_ergo.\n"
        "        ergo w; Fehler/KeinFehler.\n"
        "    }\n"
        "}\n"
        "\n"
        "ErzeugeFallbar || (s | *Spur; fehler | Bool) -> (Rahmen; Fehler)\n"
        "{\n"
        "    wenn fehler { ergo { /spur = s; /id = 55 }; Fehler/UngültigesArgument. }\n"
        "    ergo Öffne(s; 55); Fehler/KeinFehler.\n"
        "}\n"
        "\n"
        "OderErgoImAusdruck || (s | *Spur; fehler | Bool) -> Fehler\n"
        "{\n"
        "    mit ErzeugeFallbar(s; fehler) oder_ergo\n"
        "    {\n"
        "        s/Merke(56).\n"
        "    }\n"
        "    ergo Fehler/KeinFehler.\n"
        "}\n"
        "\n"
        "## Generische Routine mit Schranke `?R | MitRahmen`\n"
        "Umhülle || (r | ?R | MitRahmen; s | *Spur)\n"
        "{\n"
        "    mit x |= r\n"
        "    {\n"
        "        s/Merke(77).\n"
        "    }\n"
        "}\n"
        "\n"
        "## Comptime `#!` mit `mit`-Block\n"
        "CtTest || () -> G32\n"
        "{\n"
        "    s | Spur.\n"
        "    mit r |= Öffne(&s; 4)\n"
        "    {\n"
        "        r/Schritt(3).\n"
        "    }\n"
        "    ergo s/werte[0] + s/werte[1] - s/werte[2].\n"
        "}\n"
        "CT_WERT || #! CtTest().\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    ## 1. #! Comptime: 4 + 7 - (-7) = 18\n"
        "    annahme(CT_WERT == 18).\n"
        "\n"
        "    ## 2. Anonym, gebunden (|= und | Typ =), verschachtelt + final + mit umgebung LIFO\n"
        "    s | Spur.\n"
        "    mit Öffne(&s; 1)\n"
        "    {\n"
        "        final s/Merke(100).\n"
        "        mit umgebung/tiefe = 2\n"
        "        {\n"
        "            mit r | Rahmen = Öffne(&s; 2)\n"
        "            {\n"
        "                annahme(umgebung/tiefe == 2).\n"
        "                r/Schritt(1).\n"
        "            }\n"
        "        }\n"
        "        annahme(umgebung/tiefe == 0).\n"
        "    }\n"
        "    ## Ablauf: 1, 2, 3 (Schritt: id=3), -3 (Beende r), 100 (final), -1 (Beende 1)\n"
        "    annahme(s/anzahl == 6).\n"
        "    annahme(s/werte[0] == 1 ∧ s/werte[1] == 2 ∧ s/werte[2] == 3 ∧ s/werte[3] == -3 ∧ s/werte[4] == 100 ∧ s/werte[5] == -1).\n"
        "\n"
        "    ## 3. Option[T]: /Nichts (weder Rumpf noch Beende) & /Etwas (gebunden, ausgepackt, expliziter Typ)\n"
        "    s2 | Spur.\n"
        "    ui | Ui = { /spur = &s2 }.\n"
        "    mit ui.\n"
        "    mit Spalte(5)\n"
        "    {\n"
        "        mit Dialog(unwahr; 6)\n"
        "        {\n"
        "            s2/Merke(666).\n"
        "        }\n"
        "        mit d | Rahmen = Dialog(wahr; 7)\n"
        "        {\n"
        "            d/Schritt(2).\n"
        "        }\n"
        "    }\n"
        "    ## Ablauf: 5, 7, 9, -9, -5\n"
        "    annahme(s2/anzahl == 5).\n"
        "    annahme(s2/werte[0] == 5 ∧ s2/werte[1] == 7 ∧ s2/werte[2] == 9 ∧ s2/werte[3] == -9 ∧ s2/werte[4] == -5).\n"
        "\n"
        "    ## 4. Frühes Verlassen: ergo, raus, weiter, oder_ergo, wert\n"
        "    s3 | Spur.\n"
        "    annahme(FrühesErgo(&s3) == 25).\n"
        "    annahme(s3/anzahl == 4 ∧ s3/werte[0] == 10 ∧ s3/werte[1] == 20 ∧ s3/werte[2] == -20 ∧ s3/werte[3] == -10).\n"
        "\n"
        "    s4 | Spur.\n"
        "    für i | 1..=3\n"
        "    {\n"
        "        mit Öffne(&s4; i)\n"
        "        {\n"
        "            wenn i == 2 { weiter. }\n"
        "            wenn i == 3 { raus. }\n"
        "            s4/Merke(100 + i).\n"
        "        }\n"
        "    }\n"
        "    ## i=1: 1, 101, -1; i=2: 2, -2; i=3: 3, -3\n"
        "    annahme(s4/anzahl == 7).\n"
        "    annahme(s4/werte[0] == 1 ∧ s4/werte[1] == 101 ∧ s4/werte[2] == -1 ∧ s4/werte[3] == 2 ∧ s4/werte[4] == -2 ∧ s4/werte[5] == 3 ∧ s4/werte[6] == -3).\n"
        "\n"
        "    s5 | Spur.\n"
        "    _; fe |= MitOderErgo(&s5; wahr).\n"
        "    annahme(fe == Fehler/NichtGefunden).\n"
        "    ## 40, 30, -30, -40\n"
        "    annahme(s5/anzahl == 4 ∧ s5/werte[0] == 40 ∧ s5/werte[1] == 30 ∧ s5/werte[2] == -30 ∧ s5/werte[3] == -40).\n"
        "\n"
        "    ## oder_ergo im Rahmen-Ausdruck: bei Fehler darf Beende nicht laufen\n"
        "    s5b | Spur.\n"
        "    fe2 |= OderErgoImAusdruck(&s5b; wahr).\n"
        "    annahme(fe2 == Fehler/UngültigesArgument ∧ s5b/anzahl == 0).\n"
        "    fe3 |= OderErgoImAusdruck(&s5b; unwahr).\n"
        "    annahme(fe3 == Fehler/KeinFehler ∧ s5b/anzahl == 3 ∧ s5b/werte[0] == 55 ∧ s5b/werte[1] == 56 ∧ s5b/werte[2] == -55).\n"
        "\n"
        "    ## wert in weiche-Arm\n"
        "    s6 | Spur.\n"
        "    wv | G32 = weiche 1\n"
        "    {\n"
        "        1 => { mit Öffne(&s6; 11) { wert 88. } }\n"
        "        sonst => 0\n"
        "    }.\n"
        "    annahme(wv == 88 ∧ s6/anzahl == 2 ∧ s6/werte[0] == 11 ∧ s6/werte[1] == -11).\n"
        "\n"
        "    ## 5. *T, Option[*T] (Nische), *dyn MitRahmen, LeerRahmen, Generik\n"
        "    s7 | Spur.\n"
        "    orig | Rahmen = { /spur = &s7; /id = 50 }.\n"
        "    mit p |= &orig\n"
        "    {\n"
        "        p/id = 51.\n"
        "    }\n"
        "    annahme(orig/id == 51 ∧ s7/anzahl == 1 ∧ s7/werte[0] == -51).\n"
        "\n"
        "    opt_zgr | Option[*Rahmen] = /Etwas(&orig).\n"
        "    mit pz |= opt_zgr\n"
        "    {\n"
        "        pz/id = 52.\n"
        "    }\n"
        "    annahme(orig/id == 52 ∧ s7/anzahl == 2 ∧ s7/werte[1] == -52).\n"
        "\n"
        "    dyn_r | *dyn MitRahmen = &orig.\n"
        "    mit dyn_r\n"
        "    {\n"
        "        orig/id = 53.\n"
        "    }\n"
        "    annahme(s7/anzahl == 3 ∧ s7/werte[2] == -53).\n"
        "\n"
        "    lr | LeerRahmen.\n"
        "    mit lr { }\n"
        "    annahme(leer_beendet == 1).\n"
        "    opt_lr | Option[LeerRahmen] = /Etwas(lr).\n"
        "    mit opt_lr { }\n"
        "    annahme(leer_beendet == 2).\n"
        "\n"
        "    s8 | Spur.\n"
        "    gr | GenRahmen[G32] = { /spur = &s8; /wert = 12 }.\n"
        "    Umhülle(gr; &s8).\n"
        "    annahme(s8/anzahl == 2 ∧ s8/werte[0] == 77 ∧ s8/werte[1] == 999).\n"
        "\n"
        "    ergo 42.\n"
        "}\n";

    QS_e2e_ergebnis_t e = qs_e2e_ausführen(schöpfer, "e2e_mit_block.sss", quelle, 1000000);
    TEST_ANNAHME_GL_G32(1, e.kompilierung_ok, "mit-Block Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, e.vm_ergebnis.erfolgreich, "mit-Block Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, (g32)e.vm_ergebnis.rückgabe_ganz, "mit-Block Ergebnis muss 42 sein");
    return prüfung_ergebnis_erfolg();
}

static w32
ir_vm_hat_diagnose_mit_text(SPF_schöpfer_t* schöpfer, const char* dateiname, const char* quelltext, const char* erwartet)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, schöpfer->bs);
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);

    SPF_lexer_t* lexer = spf_lexer(&sp, bis_text((char*)dateiname), bis_text((char*)quelltext));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&lokal, lexer, 0);
    spf_diagnostik_übernehmen(&sp, diag, &lexer->diagnostik);

    SPF_syntax_t* syntax = spf_syntax(&lokal, bis_text((char*)dateiname), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    spf_diagnostik_übernehmen(&sp, diag, &syntax->diagnostik);

    if (!spf_diagnostik_hat_abbruchgrund(*diag))
    {
        SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
        sem_system_zone_init(&sp, system);
        SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
        SEM_t* sem = sem_neu(&sp, asb, system, global);
        sem_starten(&lokal, sem, true);
        spf_diagnostik_übernehmen(&sp, diag, sem->diagnostik);
    }

    w32 gefunden = false;
    g32 anz = bis_feld_anzahl(diag->meldungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        if (m != NULL && m->fehler != NULL && m->fehler->text.daten != NULL &&
            (erwartet == NULL || strstr(m->fehler->text.daten, erwartet) != NULL))
        {
            gefunden = true;
            break;
        }
    }

    bis_speicher_arena_zerstören(&sp);
    return gefunden;
}

Prüfung_Ergebnis
ir_vm_prüfer_mit_block_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;

    // 1. Typ ohne MitRahmen
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_kein_vertrag.sss",
            "Ausführen || () { mit 42 { } }\n",
            "MitRahmen"),
        "Typ ohne MitRahmen muss Diagnose mit 'MitRahmen' melden");

    // 2. Typ mit MitFreigabe (muss abgelehnt werden — strikt getrennt von MitRahmen!)
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_freigabe.sss",
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "Ressource || schablone { x | G32. }\n"
            "impl MitFreigabe für Ressource { Freigeben || (*ego) { } }\n"
            "Ausführen || () { r | Ressource. mit r { } }\n",
            "MitRahmen"),
        "MitFreigabe darf nicht als MitRahmen akzeptiert werden");

    // 3. Option[T] wobei T kein MitRahmen erfüllt
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_option.sss",
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "Ausführen || () { o | Option[G32] = /Etwas(1). mit o { } }\n",
            "MitRahmen"),
        "Option[G32] ohne MitRahmen muss Diagnose melden");

    // 4. Falscher expliziter Typ `mit r | G32 = ...`
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_typ.sss",
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "R || schablone { x | G32. }\n"
            "impl MitRahmen für R { Beende || (*ego) { } }\n"
            "Ausführen || () { a | R. mit r | G32 = a { } }\n",
            NULL),
        "Unpassender expliziter Typ im gebundenen mit-Block muss Diagnose melden");

    // 5. Generische Routine ohne MitRahmen-Schranke
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_generik.sss",
            "F || (r | ?R) { mit r { } }\n"
            "Ausführen || () { }\n",
            "MitRahmen"),
        "Generik ohne MitRahmen-Schranke muss bei Definitionsprüfung fehlschlagen");

    // 6. Syntaxfehler `mit x = r { }` statt `mit x |= r { }`
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_syntax.sss",
            "Ausführen || () { mit x = 1 { } }\n",
            "|="),
        "'mit x = ...' muss auf '|=' hinweisen");

    // 7. Kein impliziter Namens-Import der Rahmenfelder
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_kein_import.sss",
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "R || schablone { geheim | G32. }\n"
            "impl MitRahmen für R { Beende || (*ego) { } }\n"
            "Ausführen || () -> G32 { a | R. mit a { ergo geheim. } }\n",
            NULL),
        "mit-Block darf Felder des Rahmens nicht implizit in den Bereich importieren");

    // 8. Zuweisungsprüfung: Option[T]-mit-Block initialisiert nicht-nullbare Variable nicht sicher
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "mit_fehler_undef.sss",
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "R || schablone { x | G32. }\n"
            "impl MitRahmen für R { Beende || (*ego) { } }\n"
            "Ausführen || () -> G32 { a | R. k | G32 = 5. o | Option[R] = /Etwas(a). v | *G32. mit o { v = &k. } ergo *v. }\n",
            NULL),
        "Option-mit-Block darf nicht-nullbare Variable danach nicht als sicher initialisiert werten");

    // Gegenprobe: unbedingter mit-Block initialisiert nicht-nullbare Variable sicher
    TEST_ANNAHME(
        !ir_vm_hat_diagnose_mit_text(schöpfer, "mit_ok_definitiv.sss",
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "R || schablone { x | G32. }\n"
            "impl MitRahmen für R { Beende || (*ego) { } }\n"
            "Ausführen || () -> G32 { a | R. k | G32 = 5. v | *G32. mit a { v = &k. } ergo *v. }\n",
            NULL),
        "Unbedingter mit-Block muss Zuweisung an nicht-nullbare Variable anerkennen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_vereinigung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;

    static const char* quelle =
        "Speicher || #import \"std/speicher.sss\".\n"
        "Kern     || #import \"std/kern.sss\".\n"
        "Selbst   || #import \"std/selbst.sss\".\n"
        "mit Kern.\n"
        "mit Speicher/{TypGröße; TypAusrichtung}.\n"
        "\n"
        "Leer || vereinigung { }\n"
        "\n"
        "#marke bit_darstellung\n"
        "ZahlBits || vereinigung\n"
        "{\n"
        "    #marke roh\n"
        "    ganz  | N32.\n"
        "    komma | D32.\n"
        "    bytes | [4]N8.\n"
        "}\n"
        "\n"
        "impl Gleich für ZahlBits\n"
        "{\n"
        "    IstGleich || (*ego; andere | *Ego) -> Bool { ergo ego/ganz == andere/ganz. }\n"
        "}\n"
        "\n"
        "Kennung || vertrag { Wert || (*ego) -> N32. }\n"
        "impl Kennung für ZahlBits { Wert || (*ego) -> N32 { ergo ego/ganz. } }\n"
        "\n"
        "Ungerade || vereinigung { a | [5]N8. b | N32. }\n"
        "LangU    || vereinigung { a | [9]N8. b | N64. }\n"
        "\n"
        "## Schablone in Vereinigung eingebettet\n"
        "Vek2Felder || schablone { x, y | D32. }\n"
        "Vek2 || vereinigung\n"
        "{\n"
        "    mit xy | Vek2Felder.\n"
        "    e      | [2]D32.\n"
        "}\n"
        "LiesX || (p | *Vek2Felder) -> D32 { ergo p/x. }\n"
        "\n"
        "## Vereinigung in Schablone eingebettet (inkl. zweistufiger Einbettung)\n"
        "Maus || schablone { mx, my | G32. }\n"
        "EreignisInhalt || vereinigung\n"
        "{\n"
        "    taste    | N32.\n"
        "    mit maus | Maus.\n"
        "}\n"
        "Ereignis || schablone\n"
        "{\n"
        "    art        | N32.\n"
        "    mit inhalt | EreignisInhalt.\n"
        "}\n"
        "LiesTaste || (u | *EreignisInhalt) -> N32 { ergo u/taste. }\n"
        "\n"
        "## Generisch + #wenn in Vereinigung\n"
        "Paar[A; B] || vereinigung\n"
        "{\n"
        "    a | A.\n"
        "    b | B.\n"
        "    #wenn wahr { c | N8. }\n"
        "    sonst      { d | [128]N8. }\n"
        "}\n"
        "\n"
        "## Pragmatisch: Vereinigung mit nicht-nullbarem Zeigerfeld\n"
        "MitZeiger || vereinigung\n"
        "{\n"
        "    zgr  | *G32.\n"
        "    zahl | N64.\n"
        "}\n"
        "\n"
        "MitParam || (mit z | *ZahlBits) -> N32 { ergo ganz. }\n"
        "\n"
        "EinsBits || () -> ZahlBits { ergo { /komma = 1,0 }. }\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    ## 1. Layout: Größe & Ausrichtung\n"
        "    annahme(TypGröße(Leer) == 0 ∧ TypAusrichtung(Leer) == 1).\n"
        "    annahme(TypGröße(ZahlBits) == 4 ∧ TypAusrichtung(ZahlBits) == 4).\n"
        "    annahme(TypGröße(Ungerade) == 8 ∧ TypAusrichtung(Ungerade) == 4).\n"
        "    annahme(TypGröße(LangU) == 16 ∧ TypAusrichtung(LangU) == 8).\n"
        "    annahme(TypGröße(Vek2) == 8 ∧ TypAusrichtung(Vek2) == 4).\n"
        "    annahme(TypGröße(Ereignis) == 12 ∧ TypAusrichtung(Ereignis) == 4).\n"
        "\n"
        "    ## 2. Bit-Uminterpretation, Vertrag, *dyn & mit-Anweisung/-Parameter\n"
        "    z | ZahlBits = { /komma = 1,0 }.\n"
        "    annahme(z/ganz == 16b3f800000).\n"
        "    annahme(z/bytes[0] == 0 ∧ z/bytes[1] == 0 ∧ z/bytes[2] == 128 ∧ z/bytes[3] == 63).\n"
        "    z2 | ZahlBits = { /ganz = 16b3f800000 }.\n"
        "    annahme(z == z2).\n"
        "    d | *dyn Kennung = &z.\n"
        "    annahme(d/Wert() == 16b3f800000).\n"
        "    annahme(MitParam(&z) == 16b3f800000).\n"
        "    {\n"
        "        mit z.\n"
        "        annahme(ganz == 16b3f800000).\n"
        "    }\n"
        "\n"
        "    ## 3. Deterministische Restbytes bei Literal-Neuzuweisung\n"
        "    p | Paar[N64; N8] = { /a = 16bFFFFFFFFFFFFFFFF }.\n"
        "    annahme(TypGröße(Paar[N64; N8]) == 8).\n"
        "    p = { /b = 16b42 }.\n"
        "    annahme(p/a == 16b42 ∧ p/c == 16b42).\n"
        "\n"
        "    ## 4. mit-Einbettung in beide Richtungen + Zeigerumwandlung\n"
        "    v | Vek2 = { /x = 3,0; /y = 4,0 }.\n"
        "    annahme(v/e[0] == 3,0 ∧ v/e[1] == 4,0).\n"
        "    annahme(LiesX(&v) == 3,0).\n"
        "    v/e[1] = 7,0.\n"
        "    annahme(v/y == 7,0).\n"
        "\n"
        "    ev | Ereignis = { /art = 1; /taste = 65 }.\n"
        "    annahme(ev/art == 1 ∧ ev/taste == 65 ∧ LiesTaste(&ev) == 65).\n"
        "    ev = { /art = 2; /mx = 10; /my = 20 }.\n"
        "    annahme(ev/art == 2 ∧ ev/mx == 10 ∧ ev/my == 20).\n"
        "\n"
        "    ## 5. Pragmatisches Zeigerfeld + Zuweisung vor dem Lesen + absturzfreies #ausgabe\n"
        "    zahl_wert | G32 = 99.\n"
        "    mz | MitZeiger.\n"
        "    mz/zgr = &zahl_wert.\n"
        "    annahme(*mz/zgr == 99).\n"
        "    mz_null | MitZeiger = { /zahl = 0 }.\n"
        "    #ausgabe mz_null\n"
        "    #ausgabe z\n"
        "\n"
        "    ## 6. Erstellungszeit (#!)\n"
        "    ct | ZahlBits = #! EinsBits().\n"
        "    annahme(ct/ganz == 16b3f800000).\n"
        "\n"
        "    ## 7. Selbstwahrnehmung\n"
        "    info | *Selbst/Symbol = Selbst/Info(ZahlBits).\n"
        "    annahme(info/größe == 4 ∧ info/ausrichtung == 4).\n"
        "    annahme(Selbst/HatFeld(ZahlBits; »komma«)).\n"
        "    annahme(Selbst/HatMarke(ZahlBits; »bit_darstellung«)).\n"
        "    annahme(Selbst/FeldTyp(ZahlBits; »komma«) == Selbst/Info(D32)).\n"
        "    bel | Selbst/Beliebig = &z.\n"
        "    annahme(Selbst/Länge(bel) == 3).\n"
        "    f0 | Selbst/Beliebig = Selbst/Feld(bel; 0).\n"
        "    annahme(Selbst/AlsGanzzahl(f0) == 16b3f800000).\n"
        "    weiche info/art\n"
        "    {\n"
        "        /Vereinigung(felder) =>\n"
        "        {\n"
        "            annahme(felder/länge == 3).\n"
        "            annahme(felder[0]/versatz == 0 ∧ felder[1]/versatz == 0 ∧ felder[2]/versatz == 0).\n"
        "            annahme(felder[0]/marken/länge == 1 ∧ felder[0]/marken[0] == »roh«).\n"
        "        }\n"
        "        sonst => { annahme(unwahr). }\n"
        "    }\n"
        "\n"
        "    ergo 0.\n"
        "}\n";

    QS_e2e_ergebnis_t erg = qs_e2e_isoliert(schöpfer, "e2e_vereinigung.sss", quelle, SPF_SICHERHEIT_DEBUG);
    TEST_ANNAHME_GL_G32(1, erg.kompilierung_ok, "Vereinigung-Programm muss fehlerfrei kompilieren");
    TEST_ANNAHME_GL_G32(1, erg.vm_ergebnis.erfolgreich, "Vereinigung-Programm muss fehlerfrei laufen");
    TEST_ANNAHME_GL_G32(0, (g32)erg.vm_ergebnis.rückgabe_ganz, "Rückgabewert muss 0 sein");
    TEST_ANNAHME(strstr(erg.ausgabe_text.daten, "MitZeiger [00 00 00 00 00 00 00 00]") != NULL,
        "#ausgabe auf Vereinigung mit Null-Zeigerfeld muss sichere Hex-Bytes ausgeben");
    TEST_ANNAHME(strstr(erg.ausgabe_text.daten, "ZahlBits [00 00 80 3f]") != NULL,
        "#ausgabe auf ZahlBits muss 'ZahlBits [00 00 80 3f]' ausgeben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_vereinigung_fehlerfälle_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;

    // 1. Mehr als ein Feld im Literal
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_zwei.sss",
            "U || vereinigung { a | N32. b | D32. }\n"
            "Ausführen || () { u | U = { /a = 1; /b = 2,0 }. }\n",
            "höchstens ein Feld"),
        "Vereinigungs-Literal mit zwei Feldern muss Diagnose melden");

    // 2. Konflikt über mit-Einbettung (Schablone + weiteres Feld der Vereinigung)
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_mit_konflikt.sss",
            "XY || schablone { x, y | D32. }\n"
            "V || vereinigung { mit xy | XY. e | [2]D32. }\n"
            "Ausführen || () { v | V = { /x = 1,0; /e = { 2,0; 3,0 } }. }\n",
            "höchstens ein Feld"),
        "Widersprüchliches Literal aus eingebetteter Schablone und anderem Feld muss Diagnose melden");

    // 3. Positionales Literal
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_pos.sss",
            "U || vereinigung { a | N32. b | D32. }\n"
            "Ausführen || () { u | U = { 1 }. }\n",
            "benannt"),
        "Positionales Vereinigungs-Literal muss Diagnose melden");

    // 4. Feldstandard in Vereinigung verboten
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_standard.sss",
            "U || vereinigung { a | N32 = 5. b | D32. }\n"
            "Ausführen || () { }\n",
            "Standardwert"),
        "Feldstandard in Vereinigung muss Diagnose melden");

    // 5. Kein eingebautes == ohne impl Gleich
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_gleich.sss",
            "U || vereinigung { a | N32. b | D32. }\n"
            "Ausführen || () -> Bool { x | U. y | U. ergo x == y. }\n",
            "Gleich"),
        "Vergleich auf Vereinigung ohne impl Gleich muss Diagnose melden");

    // 6. Leeres Literal {} bei nicht-nullbarem Feld
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_leer_zeiger.sss",
            "U || vereinigung { p | *G32. n | N64. }\n"
            "Ausführen || () { u | U = {}. }\n",
            NULL),
        "Leeres Literal {} für Vereinigung mit *G32 muss Diagnose melden");

    // 7. Globale Variable ohne Anfangswert bei nicht-nullbarem Feld
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_global_zeiger.sss",
            "U || vereinigung { p | *G32. n | N64. }\n"
            "g | U.\n"
            "Ausführen || () { }\n",
            NULL),
        "Globale Vereinigung mit *G32 ohne Anfangswert muss Diagnose melden");

    // 8. Lokale Variable mit nicht-nullbarem Feld lesen vor Zuweisung
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_lesen_vor_wert.sss",
            "U || vereinigung { p | *G32. n | N64. }\n"
            "Ausführen || () -> N64 { u | U. ergo u/n. }\n",
            "noch keinen Wert"),
        "Lesen einer Vereinigung mit *G32 vor Zuweisung muss Diagnose melden");

    // 9. Zirkuläre Wert-Abhängigkeit
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_zyklus.sss",
            "U || vereinigung { a | N32. u | U. }\n"
            "Ausführen || () { }\n",
            "Zirkul"),
        "Selbstenthaltende Vereinigung als Wert muss Zyklus-Diagnose melden");

    // 10. #! mit Vereinigung die Text oder Zeiger enthält
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_comptime_text.sss",
            "U || vereinigung { a | N64. t | Text. }\n"
            "Mach || () -> U { ergo { /a = 1 }. }\n"
            "Ausführen || () { u | U = #! Mach(). }\n",
            "Text"),
        "#! mit Vereinigung die ein Text-Feld enthält muss Diagnose melden");

    // 11. weiche mit Schablonen-Muster auf Vereinigung
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_weiche.sss",
            "U || vereinigung { a | N32. b | D32. }\n"
            "Ausführen || () -> N32 { u | U. ergo weiche u { { /a } => a. }. }\n",
            "Schablone"),
        "Schablonen-Muster in weiche auf Vereinigung muss Diagnose melden");

    // 12. Leere Vereinigung oder Vereinigung mit Text in fremd-Routine
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "ver_err_fremd_leer.sss",
            "C || #bibliothek »c«.\n"
            "Leer || vereinigung { }\n"
            "fremd C { F || (u | Leer) -> G32. }\n"
            "Ausführen || () { }\n",
            "leere Vereinigung"),
        "Leere Vereinigung als fremd-Wert muss Diagnose melden");

    return prüfung_ergebnis_erfolg();
}

// Anfangswerte, die über Routinen voneinander abhängen: nur ein Kreis aus Lesen ist ein Fehler (sss-0npp)
Prüfung_Ergebnis
ir_vm_prüfer_globale_kreise_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct { char* datei; const char* weg; } fälle[] = {
        { "x |= L(). L || () -> G32 { ergo x + 3. }", "»x« hängt von sich selbst ab: x → L → x." },
        { "a |= F(). F || () -> G32 { ergo G(). } G || () -> G32 { ergo b. } b |= H(). H || () -> G32 { ergo a. }",
          "a → F → G → b → H → a." },
        { "K || schablone { n | G32. } x |= L(). L || () -> K { ergo { /n = M(x) }. } M || (k | K) -> G32 { ergo k/n. }",
          "x → L → x." },
        { "p; q |= L(). L || () -> (G32; G32) { ergo 1; q. }", "p → L → q." },
        // Zwei Kreise sind zwei Meldungen, hier zählt die zweite
        { "x |= L(). L || () -> G32 { ergo x. } y |= M(). M || () -> G32 { ergo y. }", "y → M → y." },
        // Kein Lesen: Adressen, Schreiben, Rümpfe, die nur zum Wert werden
        { "f | (G32) -> G32 = (n | G32) -> G32 { ergo f(n). }.", NULL },
        { "x | *G32 = &y. y |= L(). L || () -> G32 { ergo *x. }", NULL },
        { "x |= L(). L || () -> G32 { x = 5. ergo 1. }", NULL },
        { "K || schablone { z | *K. } a | K = { /z = &b }. b | K = { /z = &a }.", NULL },
        { "x |= L(&x2). x2 | G32 = 3. L || (z | *G32) -> G32 { ergo *z. }", NULL },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, schöpfer->bs);
        char quelle[512];
        snprintf(quelle, sizeof(quelle), "%s\nAusführen || () -> G32 { ergo 0. }\n", fälle[i].datei);
        BIS_text_t name = bis_text("globale_kreise.sss");
        SPF_lexer_t* lexer = spf_lexer(&sp, name, bis_text(quelle));
        SYN_asb_t* asb = spf_syn_starten(spf_syntax(&lokal, name, spf_lexer_starten(&lokal, lexer, 0)), 0);
        SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
        sem_system_zone_init(&sp, system);
        SEM_t* sem = sem_neu(&sp, asb, system, spf_sem_zone(&sp, bis_text("global"), system));
        sem_starten(&lokal, sem, true);
        w32 semantik_ok = bis_feld_anzahl(sem->diagnostik->meldungen) == 0;
        SPF_senker_t* senker = spf_senker_erstellen(&sp);
        spf_senker_init(&sp, senker, &lokal, asb, sem);
        if (semantik_ok)
        {
            spf_senker_ausführen(senker);
        }
        g32 anzahl = bis_feld_anzahl(sem->diagnostik->meldungen);
        w32 passt = semantik_ok && (fälle[i].weg == NULL ? anzahl == 0 : anzahl > 0);
        if (passt && fälle[i].weg != NULL)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, anzahl - 1);
            passt = m->fehler->kennung == SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT &&
                strstr(m->fehler->text.daten, fälle[i].weg) != NULL;
        }
        bis_speicher_arena_zerstören(&sp);
        TEST_ANNAHME(passt, fälle[i].datei);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_typkonstanten_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;

    // 1. Eingebaute Konstanten für N8..N128, G8..G128, D32, D64, Aliase, #wenn, Generik, weiche, Feldstandards & impl
    QS_e2e_ergebnis_t erg = qs_e2e_ausführen(schöpfer, "typkonstanten_voll.sss",
        "Byte || typ = N8.\n"
        "KEIN || N32/MAX.\n"
        "MAX128 || N128/MAX.\n"
        "\n"
        "#wenn N8/MAX == 255 ∧ G64/BITS == 64 ∧ D64/MANTISSE_BITS == 53 ∧ D32/STELLEN == 6\n"
        "{\n"
        "    BEDINGT_OK || 1.\n"
        "}\n"
        "sonst\n"
        "{\n"
        "    #fehler »Typkonstanten in #wenn fehlgeschlagen«\n"
        "}\n"
        "\n"
        "Punkt || schablone { x, y | D64. }\n"
        "impl Punkt\n"
        "{\n"
        "    URSPRUNG | Ego = { /x = 0,0; /y = 0,0 }.\n"
        "    EINS     | Punkt = { /x = 1,0; /y = 1,0 }.\n"
        "    FAKTOR   | D64 = 2,5.\n"
        "    NAME     | Text = »Punkt«.\n"
        "    GROSS    | N128 = N128/MAX.\n"
        "    BERECHNET | G32 = #! (3 * 14).\n"
        "}\n"
        "\n"
        "Begrenzt || vertrag\n"
        "{\n"
        "    UNTEN | Ego.\n"
        "    OBEN  | Ego.\n"
        "}\n"
        "impl Begrenzt für G32\n"
        "{\n"
        "    UNTEN | G32 = G32/MIN.\n"
        "    OBEN  | G32 = G32/MAX.\n"
        "}\n"
        "\n"
        "VertragOben || (x | ?T | Begrenzt) -> T { ergo T/OBEN. }\n"
        "\n"
        "TypBits || (x | ?T) -> N64\n"
        "{\n"
        "    #wenn T/BITS == 8 { ergo 8. }\n"
        "    sonst #wenn T/BITS == 32 { ergo 32. }\n"
        "    sonst { ergo T/BITS. }\n"
        "}\n"
        "\n"
        "Kasten || schablone\n"
        "{\n"
        "    index | N32 = N32/MAX.\n"
        "    ort   | Punkt = Punkt/EINS.\n"
        "}\n"
        "\n"
        "Einordnen || (x | G32) -> G32\n"
        "{\n"
        "    ergo weiche x\n"
        "    {\n"
        "        G32/MIN     => 1.\n"
        "        G32/MAX     => 2.\n"
        "        G32/MIN..0  => 3.\n"
        "        0..=G32/MAX => 4.\n"
        "    }.\n"
        "}\n"
        "\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    annahme(BEDINGT_OK == 1 ∧ KEIN == 4294967295 ∧ MAX128 == N128/MAX).\n"
        "    annahme(N8/MIN == 0 ∧ N8/MAX == 255 ∧ N8/BITS == 8 ∧ Byte/MAX == 255 ∧ Byte/BITS == 8).\n"
        "    annahme(N16/MIN == 0 ∧ N16/MAX == 65535 ∧ N16/BITS == 16).\n"
        "    annahme(N32/MIN == 0 ∧ N32/MAX == 4294967295 ∧ N32/BITS == 32).\n"
        "    annahme(N64/MIN == 0 ∧ N64/MAX == 18446744073709551615 ∧ N64/BITS == 64).\n"
        "    annahme(N128/MIN == 0 ∧ N128/MAX == 340282366920938463463374607431768211455 ∧ N128/BITS == 128).\n"
        "    annahme(G8/MIN == -128 ∧ G8/MAX == 127 ∧ G8/BITS == 8).\n"
        "    annahme(G16/MIN == -32768 ∧ G16/MAX == 32767 ∧ G16/BITS == 16).\n"
        "    annahme(G32/MIN == -2147483648 ∧ G32/MAX == 2147483647 ∧ G32/BITS == 32).\n"
        "    annahme(G64/MIN == -9223372036854775808 ∧ G64/MAX == 9223372036854775807 ∧ G64/BITS == 64).\n"
        "    annahme(G128/BITS == 128 ∧ G128/MAX > 0 ∧ G128/MIN < 0 ∧ G128/MIN +% G128/MAX == -1).\n"
        "    annahme(D32/BITS == 32 ∧ D32/MANTISSE_BITS == 24 ∧ D32/STELLEN == 6).\n"
        "    annahme(D32/MIN == -D32/MAX ∧ D32/MIN_POSITIV > 0,0 ∧ 1,0 + D32/EPSILON > 1,0).\n"
        "    annahme(D32/UNENDLICH > D32/MAX ∧ D32/NEG_UNENDLICH < D32/MIN ∧ D32/NAN != D32/NAN).\n"
        "    annahme(D64/BITS == 64 ∧ D64/MANTISSE_BITS == 53 ∧ D64/STELLEN == 15).\n"
        "    annahme(D64/MIN == -D64/MAX ∧ D64/MIN_POSITIV > 0,0 ∧ 1,0 + D64/EPSILON > 1,0).\n"
        "    annahme(D64/UNENDLICH > D64/MAX ∧ D64/NEG_UNENDLICH < D64/MIN ∧ D64/NAN != D64/NAN).\n"
        "    annahme(TypBits(N8(0)) == 8 ∧ TypBits(G32(0)) == 32 ∧ TypBits(D64(0)) == 64).\n"
        "    annahme(VertragOben(G32(0)) == G32/MAX).\n"
        "    annahme(Einordnen(G32/MIN) == 1 ∧ Einordnen(G32/MAX) == 2 ∧ Einordnen(-5) == 3 ∧ Einordnen(0) == 4).\n"
        "    b | N8 = N8/MAX.\n"
        "    rb | G32 = weiche b { 0..=N8/MAX => 7. sonst => 0. }.\n"
        "    annahme(rb == 7).\n"
        "    puffer | [N8/BITS]N8.\n"
        "    annahme(puffer/länge == 8).\n"
        "    k | Kasten.\n"
        "    annahme(k/index == N32/MAX ∧ k/ort/x == 1,0 ∧ k/ort/y == 1,0).\n"
        "    annahme(Punkt/URSPRUNG/x == 0,0 ∧ Punkt/FAKTOR == 2,5 ∧ Punkt/NAME == »Punkt«).\n"
        "    annahme(Punkt/GROSS == N128/MAX ∧ Punkt/BERECHNET == 42).\n"
        "    ergo 42.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, erg.kompilierung_ok, "Typkonstanten E2E: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, erg.vm_ergebnis.erfolgreich, "Typkonstanten E2E: VM-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, (g32)erg.vm_ergebnis.rückgabe_ganz, "Typkonstanten E2E: falsches Ergebnis");

    // 2. Fehlerfälle & Diagnosen
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "tk_err_unbekannt.sss",
            "Ausführen || () -> G32 { ergo G32/UNBEKANNT. }\n", NULL),
        "Unbekannte Typkonstante muss Diagnose melden");

    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "tk_err_schmal.sss",
            "Ausführen || () { x | N8 = N32/MAX. }\n", NULL),
        "Zuweisung N32/MAX an N8 muss Typinkompatibilität melden");

    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "tk_err_laufzeit.sss",
            "Hole || () -> G32 { ergo 5. }\n"
            "S || schablone { a | G32. }\n"
            "impl S { WERT | G32 = Hole(). }\n"
            "Ausführen || () { }\n",
            "Erstellungszeit"),
        "Laufzeitausdruck als assoziierte Konstante in impl muss Diagnose melden");

    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "tk_err_vertrag_fehlt.sss",
            "V || vertrag { K | G32. }\n"
            "S || schablone { a | G32. }\n"
            "impl V für S { }\n"
            "Ausführen || () { }\n",
            "assoziierte Konstante"),
        "Fehlende assoziierte Konstante in impl Vertrag muss Diagnose melden");

    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "tk_err_vertrag_typ.sss",
            "V || vertrag { K | G32. }\n"
            "S || schablone { a | G32. }\n"
            "impl V für S { K | Text = »falsch«. }\n"
            "Ausführen || () { }\n",
            NULL),
        "Falscher Typ einer assoziierten Vertragskonstante muss Diagnose melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
ir_vm_prüfer_variante_ganzzahl_umwandlung_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;

    // 1. Gültige Umwandlungen: nutzdatenfreie Varianten mit impliziten, expliziten & negativen Diskriminanten,
    //    als Variable, Literale, in Konstanten, Feldgrößen und #wenn
    QS_e2e_ergebnis_t erg = qs_e2e_ausführen(schöpfer, "variante_ganzzahl.sss",
        "Art || variante(N8)\n"
        "{\n"
        "    Text.\n"
        "    Fläche.\n"
        "    Kommentar.\n"
        "}\n"
        "ART_ANZAHL || N64(Art/Kommentar) + 1.\n"
        "Tafel || schablone { werte | [ART_ANZAHL]G32. }\n"
        "Fläche || (t | *Tafel) -> G32 { ergo t/werte[0]. }\n"
        "Vergleich || variante(G8)\n"
        "{\n"
        "    Kleiner = -1.\n"
        "    Gleich = 0.\n"
        "    Größer = 1.\n"
        "}\n"
        "Code || variante\n"
        "{\n"
        "    Ok = 200.\n"
        "    Fehlt = 404.\n"
        "}\n"
        "#wenn N64(Art/Kommentar) == 2 { KONST_OK || wahr. } sonst { KONST_OK || unwahr. }\n"
        "Stelle || (a | Art) -> N64 { ergo N64(a). }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    annahme(ART_ANZAHL == 3 ∧ KONST_OK).\n"
        "    tafel | [N64(Art/Kommentar) + 1]G32 = { 10; 20; 30 }.\n"
        "    t | Tafel = { /werte = { 7; 8; 9 } }.\n"
        "    annahme(Fläche(&t) == 7).\n"
        "    a | Art = /Fläche.\n"
        "    annahme(N64(a) == 1 ∧ N8(a) == 1 ∧ G32(a) == 1).\n"
        "    annahme(tafel[N64(a)] == 20 ∧ tafel[Stelle(/Kommentar)] == 30).\n"
        "    v | Vergleich = /Kleiner.\n"
        "    annahme(G64(v) == -1 ∧ G8(v) == -1 ∧ G32(Vergleich/Größer) == 1).\n"
        "    c | Code = /Fehlt.\n"
        "    annahme(N64(c) == 404 ∧ G32(Code/Ok) == 200).\n"
        "    ergo 42.\n"
        "}\n",
        0);

    TEST_ANNAHME_GL_G32(1, erg.kompilierung_ok, "Variante->Ganzzahl E2E: Kompilierung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, erg.vm_ergebnis.erfolgreich, "Variante->Ganzzahl E2E: VM-Ausführung fehlgeschlagen");
    TEST_ANNAHME_GL_G32(42, (g32)erg.vm_ergebnis.rückgabe_ganz, "Variante->Ganzzahl E2E: falsches Ergebnis");

    // 2. Fehlerfälle: Variante mit Nutzdaten sowie Umwandlung in Dezimalzahl / Bool müssen abgelehnt werden
    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "var_err_payload.sss",
            "Form || variante { Leer. Kreis | D32. }\n"
            "Ausführen || () -> N64 { f | Form = /Leer. ergo N64(f). }\n",
            NULL),
        "Variante mit Nutzdaten darf nicht nach N64 umgewandelt werden");

    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "var_err_dezimal.sss",
            "Art || variante(N8) { A. B. }\n"
            "Ausführen || () -> D64 { a | Art = /B. ergo D64(a). }\n",
            NULL),
        "Variante darf nicht direkt nach D64 umgewandelt werden");

    TEST_ANNAHME(
        ir_vm_hat_diagnose_mit_text(schöpfer, "var_err_bool.sss",
            "Art || variante(N8) { A. B. }\n"
            "Ausführen || () -> Bool { a | Art = /B. ergo Bool(a). }\n",
            NULL),
        "Variante darf nicht direkt nach Bool umgewandelt werden");

    return prüfung_ergebnis_erfolg();
}

// --- JIT der VM ---

// Dasselbe Artefakt einmal nur interpretiert, einmal mit sofort übersetzten Routinen. Von den Ergebnissen gelten
// danach nur die Zahlen: Der Speicher der Läufe ist wieder frei.
static w32
qs_jit_gleich(
    void* artefakt, n64 max_schritte, w32 ohne_sse42, SPF_backend_ergebnis_t* ohne, SPF_backend_ergebnis_t* mit)
{
    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t* sp = &speicher;
    SPF_backend_ergebnis_t* erg[2] = { ohne, mit };
    SPF_ausgabe_puffer_t puffer[2];
    for (g32 i = 0; i < 2; ++i)
    {
        bis_sf_init(&puffer[i]);
        SPF_backend_optionen_t opt = {
            .max_schritte = max_schritte, .ausgabe_puffer = &puffer[i], .ohne_jit = i == 0, .jit_schwelle = 1,
            .jit_ohne_sse42 = ohne_sse42,
        };
        *erg[i] = spf_vm_backend().Ausführen(sp, artefakt, bis_text("Ausführen"), opt);
    }
    w32 gleich = ohne->erfolgreich == mit->erfolgreich && ohne->schritte_ausgeführt == mit->schritte_ausgeführt &&
        ohne->rückgabe_ganz == mit->rückgabe_ganz &&
        bis_text_vergleichen(ohne->fehler_text, mit->fehler_text) == 0 &&
        bis_sf_anzahl(&puffer[0]) == bis_sf_anzahl(&puffer[1]);
    for (n64 i = 0; gleich && i < bis_sf_anzahl(&puffer[0]); ++i)
    {
        gleich = bis_sf_wert(&puffer[0], i) == bis_sf_wert(&puffer[1], i);
    }
    bis_speicher_arena_zerstören(&speicher);
    return gleich;
}

static void*
qs_jit_artefakt(BIS_speicher_t* sp, SPF_schöpfer_t* schöpfer, const char* name, const char* quelle, SPF_sicherheits_modus_e modus)
{
    SPF_schöpfer_t* lokal = (SPF_schöpfer_t*)sp->Anfordern(sp, sizeof(SPF_schöpfer_t));
    *lokal = spf_schöpfer(sp, sp, schöpfer->bs);
    QS_e2e_ergebnis_t erg = qs_e2e_ausführen_mit_modus(lokal, name, quelle, 100000, modus);
    return erg.kompilierung_ok ? spf_vm_backend().Übersetzen(sp, erg.ir_modul, spf_diagnostik(sp)) : NULL;
}

Prüfung_Ergebnis
ir_vm_prüfer_jit_prüfen(SPF_schöpfer_t* schöpfer, IR_VM_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct
    {
        char* name;
        w32 läuft; // unwahr: endet mit einem Laufzeitfehler
        const char* quelle;
    } programme[] = {
        { "jit_ganz.sss", true,
            "Bit || #import \"std/bit.sss\".\n"
            "Mische || (a | G8; b | N8; c | G16; d | N16; e | G32; f | N32; g | G64; h | N64) -> G64\n"
            "{\n"
            "    s | G64 = G64(a +% 100) + G64(b +% 200) + G64(c *% 300) + G64(d -% 7).\n"
            "    s += G64(e *% e) + G64(f *% f) + (g : 3) % 11 + G64(h : 7 % 13).\n"
            "    s += G64(e : -3) + G64(e % 5) + Bit/SchiebeRechts(g; 3) - G64(Bit/SchiebeLinks(h; 5) % 256) + G64(f : 16).\n"
            "    wenn a < 0 ∧ b > 100 { s += 1. }\n"
            "    wenn c <= -5 ∨ d >= 60000 { s -= 2. }\n"
            "    wenn h > 9000000000000000000 { s -= 77. }\n"
            "    ergo s.\n"
            "}\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    i | G64 = -40.\n"
            "    s | G64 = 0.\n"
            "    solange i < 40\n"
            "    {\n"
            "        s = s *% 31 +% Mische(G8(i); N8(i); G16(i * 700); N16(i); G32(i * 9999991); N32(i); i * 1234567891011; N64(i)).\n"
            "        i += 1.\n"
            "    }\n"
            "    #ausgabe s.\n"
            "    ergo G32(s % 65536).\n"
            "}\n" },
        // Schmale Ganzzahlen: nach dem Schieben, `~` und `-` bleibt jedes Zwischenergebnis in seinem Typ (sss-mymj)
        { "jit_schmal.sss", true,
            "Bit || #import \"std/bit.sss\".\n"
            "Links || (a | N16; w | N16) -> N16 { ergo Bit/SchiebeLinks(a; w) : 3. }\n"
            "Gleich_ || (a | N16; w | N16) -> Bool { ergo Bit/SchiebeLinks(a; w) == N16(65280). }\n"
            "Links_G || (a | G8; w | G8) -> G32 { ergo G32(Bit/SchiebeLinks(a; w)). }\n"
            "Links_32 || (a | N32; w | N32) -> N64 { ergo N64(Bit/SchiebeLinks(a; w)). }\n"
            "Um || (a | N8) -> N64 { ergo N64(~a). }\n"
            "Um_32 || (a | N32) -> N32 { ergo Bit/SchiebeRechts(~a; 16). }\n"
            "Neg || (a | G8) -> G32 { ergo G32(-a). }\n"
            "Durch || (a | G32; b | G32) -> G64 { ergo G64(a : b). }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    s | G64 = 0.\n"
            "    für i | 0..60\n"
            "    {\n"
            "        annahme(Links(64767; 8) == 21760).\n"
            "        annahme(Gleich_(64767; 8)).\n"
            "        annahme(Links_G(127; 1) == -2 ∧ Links_G(1; 7) == -128).\n"
            "        annahme(Links_32(4294967295; 4) == 4294967280).\n"
            "        annahme(Um(5) == 250 ∧ Um_32(65535) == 65535).\n"
            "        annahme(Neg(-128) == -128).\n"
            "        annahme(Durch(-2147483648; -1) == -2147483648).\n"
            "        s += G64(Links(N16(i * 1001); 5)) + G64(Links_G(G8(i); 3)) + G64(Um(N8(i))).\n"
            "    }\n"
            "    #ausgabe s.\n"
            "    ergo 0.\n"
            "}\n" },
        // Kleinste Zahl : -1 bricht um, auch in G64, wo der Prozessor sonst einen Fehler auslöst (sss-ij1e)
        { "jit_minus_eins.sss", true,
            "Teile || (a | G64; b | G64) -> G64 { ergo a : b. }\n"
            "Rest || (a | G64; b | G64) -> G64 { ergo a % b. }\n"
            "Fest || (a | G64) -> G64 { ergo a : -1 +% a % -1. }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    s | G64 = 0.\n"
            "    für i | 0..60\n"
            "    {\n"
            "        t | G64 = G64(i % 5) - 2.\n"
            "        wenn t != 0 { s = s +% Teile(G64/MIN + G64(i); t) +% Rest(G64/MIN; t). }\n"
            "        annahme(Teile(G64/MIN; -1) == G64/MIN ∧ Rest(G64/MIN; -1) == 0 ∧ Fest(G64/MIN) == G64/MIN).\n"
            "        annahme(Teile(G64/MIN; 1) == G64/MIN ∧ Teile(G64(i); -1) == G64(-i) ∧ Rest(G64(i); -1) == 0).\n"
            "    }\n"
            "    #ausgabe s.\n"
            "    ergo 0.\n"
            "}\n" },
        // Was nicht in G64 passt, wird -2^63 und dann auf den Zieltyp zugeschnitten (sss-ched)
        { "jit_wandeln.sss", true,
            "Ganz || (x | D64) -> G64 { ergo G64(x). }\n"
            "Ganz32 || (x | D32) -> G64 { ergo G64(x). }\n"
            "Schmal || (x | D64) -> G32 { ergo G32(x). }\n"
            "Byte || (x | D64) -> N8 { ergo N8(x). }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    für i | 0..60\n"
            "    {\n"
            "        groß | D64 = 100000000000000000000,0.\n"
            "        unendlich | D64 = groß.\n"
            "        für k | 0..5 { unendlich = unendlich * unendlich. }\n"
            "        nan | D64 = unendlich - unendlich.\n"
            "        annahme(Ganz(unendlich) == G64/MIN ∧ Ganz(-unendlich) == G64/MIN ∧ Ganz(nan) == G64/MIN).\n"
            "        annahme(Ganz(groß) == G64/MIN ∧ Ganz(-groß) == G64/MIN).\n"
            "        annahme(Ganz32(D32(unendlich)) == G64/MIN ∧ Ganz32(D32(nan)) == G64/MIN).\n"
            "        annahme(Schmal(unendlich) == 0 ∧ Schmal(nan) == 0 ∧ Byte(-unendlich) == 0).\n"
            // Die Grenzen selbst: 2^63 passt nicht, die nächstkleinere Kommazahl und -2^63 schon
            "        annahme(Ganz(9223372036854775808,0) == G64/MIN ∧ Ganz(-9223372036854775808,0) == G64/MIN).\n"
            "        annahme(Ganz(9223372036854774784,0) == 9223372036854774784).\n"
            "        annahme(Ganz(-2,9) == -2 ∧ Ganz(2,9) == 2 ∧ Schmal(4294967297,5) == 1 ∧ Byte(-1,5) == 255).\n"
            "    }\n"
            "    ergo 0.\n"
            "}\n" },
        { "jit_gleit.sss", true,
            "Ausführen || () -> G32\n"
            "{\n"
            "    x | D64 = 0,5.\n"
            "    y | D32 = 0,1.\n"
            "    treffer | G32 = 0.\n"
            "    nan | D64 = 0,0.\n"
            "    i | G32 = 0.\n"
            "    solange i < 60\n"
            "    {\n"
            "        x = x * 1,7 - D64(i) : 3,25.\n"
            "        y = y * 1,3 + D32(i) - D32(x).\n"
            "        wenn x < 0,0 { treffer += 1. }\n"
            "        wenn y >= 2,5 { treffer += 100. }\n"
            "        wenn i == 40 { nan = 10,0. für k | 0..12 { nan = nan * nan. } nan = nan - nan. }\n"
            "        wenn nan == nan { treffer += 1000. }\n"
            "        wenn nan != nan { treffer += 10000. }\n"
            "        wenn nan < 1,0 { treffer += 3. }\n"
            "        wenn nan >= 1,0 { treffer += 7. }\n"
            "        wenn x > 1000000,0 ∨ x < -1000000,0 { x = D64(G64(x) % 1000). }\n"
            "        i += 1.\n"
            "    }\n"
            "    #ausgabe x.\n"
            "    #ausgabe y.\n"
            "    ergo treffer.\n"
            "}\n" },
        { "jit_speicher.sss", true,
            "Klein || schablone { a | N8. b | G16. c | D32. }\n"
            "Groß || schablone { k | [3]Klein. z | G64. w | [5]G64. }\n"
            "Form || vertrag { Wert || (*ego; n | G64) -> G64. }\n"
            "impl Form für Groß { Wert || (*ego; n | G64) -> G64 { ergo ego/z + n. } }\n"
            "impl Form für Klein { Wert || (*ego; n | G64) -> G64 { ergo G64(ego/b) * n. } }\n"
            "zähler | G64 = 3.\n"
            "Kopie || (g | Groß; i | N64) -> Groß { h | Groß = g. h/k[i]/b += 2. h/w[i + 1] = g/z. ergo h. }\n"
            "Frage || (f | *dyn Form; n | G64) -> G64 { ergo f/Wert(n). }\n"
            "Doppelt || (x | G64) -> G64 { ergo x * 2. }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    g | Groß = {}.\n"
            "    feld | [70]N8.\n"
            "    f | (G64) -> G64 = Doppelt.\n"
            "    i | N64 = 0.\n"
            "    solange i < 70\n"
            "    {\n"
            "        g = Kopie(g; i % 3).\n"
            "        g/z += zähler.\n"
            "        g/k[i % 3]/a = N8(i).\n"
            "        g/k[i % 3]/c = D32(i) * 0,1.\n"
            "        feld[i] = g/k[(i + 1) % 3]/a +% 3.\n"
            "        zähler = Frage(&g; f(1)) % 1009 + Frage(&g/k[0]; 2) + G64(feld[i : 2]).\n"
            "        i += 1.\n"
            "    }\n"
            "    #ausgabe g/k[1]/c.\n"
            "    #ausgabe »Text«.\n"
            "    ergo G32(zähler + g/w[2] % 1000).\n"
            "}\n" },
        { "jit_aufrufe.sss", true,
            "Fib || (n | N64) -> N64 { wenn n < 2 { ergo n. } ergo Fib(n - 1) + Fib(n - 2). }\n"
            "Teile || (a | G64; b | G64) -> (G64; G64; Bool) { ergo a : b; a % b; a > b. }\n"
            "Viele || (a | G64; b | G64; c | D64; d | G64; e | D64; f | G64; g | G64; h | G64; i | G64; j | G64) -> G64\n"
            "{ x; y; z |= Teile(a + b * 3; G64(c > e) + f). wenn z { ergo x + y + g. } ergo x - y + h * i - j. }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    s | G64 = G64(Fib(12)).\n"
            "    i | G64 = 1.\n"
            "    solange i < 20 { s += Viele(i; s; 1,5; i; D64(i) : 10,0; 5; s; i; 3; s % 7). i += 1. }\n"
            "    ergo G32(s % 100000).\n"
            "}\n" },
        { "jit_breit.sss", true,
            "Bit || #import \"std/bit.sss\".\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    a | N128 = 1.\n"
            "    b | G128 = -5.\n"
            "    i | N64 = 1.\n"
            "    solange i < 30\n"
            "    {\n"
            "        a = a * 7 + N128(i).\n"
            "        b = b * -3 - G128(i).\n"
            "        wenn a > Bit/SchiebeLinks(N128(i); 70) { a = Bit/SchiebeRechts(a; 9). }\n"
            "        i += 1.\n"
            "    }\n"
            "    #ausgabe a.\n"
            "    #ausgabe b.\n"
            "    ergo G32(N64(a % 1000003)).\n"
            "}\n" },
        // Wege, die eine innerste Schleife verlassen, stehen im Maschinencode hinter ihr (sss-3nhi)
        { "jit_ausgänge.sss", true,
            "Quer || (x | G64) -> G64 { ergo x *% 3 -% 1. }\n"
            "Suche || (f | []G64; x | G64; d | D64) -> G64\n"
            "{\n"
            "    s | G64 = 0.\n"
            "    k | D64 = d.\n"
            "    für i | 0..f/länge\n"
            "    {\n"
            "        t |= f[i] *% 7 -% s.\n"
            "        wenn f[i] == x { u |= t *% 5. wenn u % 2 == 0 { ergo Quer(u) + G64(k). } ergo u -% s. }\n"
            "        wenn t % 11 == 3 { s = s +% t. weiter. }\n"
            "        wenn t % 13 == 5 { s = s -% Quer(t). raus. }\n"
            "        k = k * 1,25 + 0,5.\n"
            "        wenn k > 5000,0 { für j | 0..3 { s = s +% G64(j) *% t. } ergo s. }\n"
            "        wenn t % 8 <= 1 ∧ s < 196 { s = s +% Quer(t). }\n"
            "        s = s *% 3 +% G64(i).\n"
            "    }\n"
            "    ergo s +% G64(k).\n"
            "}\n"
            "Tief || (n | G64) -> G64\n"
            "{\n"
            "    s | G64 = 0.\n"
            "    für i | 0..n\n"
            "    {\n"
            "        für j | 0..n { wenn i * j == 42 { ergo s. } wenn j > i { raus. } s += i * 3 - j. }\n"
            "        j | G64 = 0.\n"
            "        solange wahr { j += 3. wenn j > i { raus. } wenn j % 2 == 0 { weiter. } s += j. }\n"
            "        wenn s > 400 { s -= 300. }\n"
            "    }\n"
            "    ergo s.\n"
            "}\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    f | [40]G64.\n"
            "    für i | 0..40 { f[i] = G64(i * i % 37). }\n"
            "    s | G64 = 0.\n"
            "    für x | -2..40 { s = s *% 31 +% Suche(f[..]; G64(x); D64(x)) +% Tief(G64(x) % 9). }\n"
            "    #ausgabe s.\n"
            "    ergo 0.\n"
            "}\n" },
        { "jit_überlauf.sss", false,
            "Ausführen || () -> G32 { s | G32 = 1. i | G32 = 0. solange i < 100 { s = s * 3 + i. i += 1. } ergo s. }\n" },
        { "jit_unterlauf.sss", false,
            "Ausführen || () -> G32 { s | N8 = 200. solange s < 255 { s -= 7. } ergo G32(s). }\n" },
        { "jit_null.sss", false,
            "Ausführen || () -> G32 { i | G32 = 20. s | G32 = 0. solange i > -5 { s += 1000 : i. i -= 1. } ergo s. }\n" },
        { "jit_tiefe.sss", false,
            "Tief || (n | N64) -> N64 { ergo Tief(n + 1) + 1. }\n"
            "Ausführen || () -> G32 { ergo G32(Tief(0)). }\n" },
        { "jit_zeiger.sss", false,
            "Ausführen || () -> G32 { feld | [4]G64. sicht | []G64 = feld. p |= sicht/daten. x | G64 = 1. i | N64 = 0.\n"
            "  solange i < 9 { x += p[i * i * i * i * 10000]. i += 1. } ergo G32(x). }\n" },
    };

    static const SPF_sicherheits_modus_e modi[] = { SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL };
    for (n64 i = 0; i < sizeof(programme) / sizeof(programme[0]); ++i)
    {
        for (g32 m = 0; m < 2; ++m)
        {
            BIS_speicher_t eigener = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
            void* artefakt = qs_jit_artefakt(&eigener, schöpfer, programme[i].name, programme[i].quelle, modi[m]);
            TEST_ANNAHME_IST_NICHT_NULL(artefakt, programme[i].name);
            SPF_backend_ergebnis_t ohne = {0};
            SPF_backend_ergebnis_t mit = {0};
            TEST_ANNAHME(qs_jit_gleich(artefakt, 200000, false, &ohne, &mit), programme[i].name);
            TEST_ANNAHME(ohne.jit_routinen == 0, "»ohne_jit« darf nichts übersetzen");
#if defined(__x86_64__) || defined(_M_X64)
            TEST_ANNAHME(mit.jit_routinen > 0, "Der JIT hat nichts übersetzt");
#endif
            TEST_ANNAHME(m == 1 || ohne.erfolgreich == programme[i].läuft, programme[i].name);

            // An jeder Stelle aufhören: Der Stand muss überall derselbe sein, auch mitten in einer Zählstrecke
            n64 gesamt = ohne.schritte_ausgeführt;
            n64 weite = gesamt / 40 + 1;
            for (n64 grenze = 1; grenze <= gesamt; grenze += grenze < 30 ? 1 : weite)
            {
                TEST_ANNAHME(qs_jit_gleich(artefakt, grenze, false, &ohne, &mit), programme[i].name);
            }
            bis_speicher_arena_zerstören(&eigener);
        }
    }
    return prüfung_ergebnis_erfolg();
}
