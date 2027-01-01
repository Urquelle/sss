#include "bis/feld.h"
#include "bis/speicher.c"
#include "bis/feld.c"
#include "bis/segment_feld.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/kette.c"
#include "bis/text.c"
#include "bis/tabelle.c"
#include "bis/intern.c"
#include "bis/wert.c"
#include "bis/bs.c"
#include "bis/pool.c"
#include "bis/json.c"
#include "dst/kmd.c"
#include "dst/eingabe.c"
#include "spf/schöpfer.c"
#include "spf/modul.c"
#include "spf/ereignis.c"
#include "spf/quelle.c"
#include "spf/spanne.c"
#include "spf/fehler.c"
#include "spf/diagnostik.c"
#include "spf/zone.c"
#include "spf/symbol.c"
#include "spf/datentyp.c"
#include "spf/zeichen.c"
#include "spf/glied.c"
#include "spf/lexer.c"
#include "spf/asb.c"
#include "spf/asb_kinder.c"
#include "spf/syntax.c"
#include "spf/semantik.c"
#include "spf/erweiterung.c"
#include "spf/ir.c"
#include "spf/ir_streng.c"
#include "spf/opt.c"
#include "spf/hlsl.c"
#include "spf/senker.c"
#include "spf/vm.c"
#include "spf/x64_kodierer.c"
#include "spf/x64_vektor.c"
#if defined(__wasm__)
#include "spf/vm_fremd_web.c"
#else
#include "spf/vm_fremd.c"
#endif
#include "spf/x64_auswahl.c"
#include "spf/x64_regalloc.c"
#include "spf/x64_objekt.c"
#include "spf/x64.c"
#include "spf/comptime.c"
#include "spf/einfügung.c"
#include "spf/bedingt.c"
#include "spf/anpassen.c"
#include "spf/parallel.c"
#include "spf/verzeichnis.c"
#include "spf/dokumentation.c"
#include "spf/lsp.c"
#include "spf/x64_inspektion.c"
#include "spf/syntaxdatei.c"
#include "spf/c_dekl.c"
#include "spf/repl.c"
#include "spf/bau.c"
#include "spf/werkbank.c"
#include "spf/inspektor.c"
#include "spf/version.h"

static void
sss_hilfe_ausgeben(void)
{
    fprintf(stdout,
        "SSS Ersteller & Bytecode-VM\n"
        "Verwendung:\n"
        "  sss.exe [Optionen] <datei.sss> [weitere_dateien.sss ...] [-- Programmargumente]\n"
        "  sss.exe -r | --repl\n"
        "  sss.exe -v | --version\n"
        "  sss.exe --lsp\n"
        "  sss.exe inspizieren [Optionen] [datei.sss]\n"
        "  sss.exe --syntax <Ziel> [-o <Pfad>]\n\n"
        "Optionen:\n"
        "  -r, --repl            Interaktive REPL-Sitzung auf der Bytecode-VM starten\n"
        "      --ohne-verlauf    Den Eingabeverlauf der REPL weder lesen noch speichern\n"
        "      --lsp             Language-Server (JSON-RPC über stdio) starten\n"
        "      --syntax <Ziel>   Syntaxdatei ausgeben: vim (auch nvim), json; mit -o in eine Datei\n"
        "      --threads <N>     Anzahl Arbeiter-Fäden für parallele Pipeline (Standard: 1, 0 = automatisch)\n"
        "  -s, --start <Name>    Startroutine wählen (Standard: Ausführen)\n"
        "      --backend <Name>  Backend wählen: vm (Standard), x64 (nativer x86-64-AOT-Ersteller) oder eine Erweiterung\n"
        "      --durchlauf <Name>\n"
        "                        Die Zwischensprache (IR) von einer Erweiterung ändern lassen; mehrfach möglich, in dieser Reihenfolge\n"
        "  -o, --ausgabe <Pfad>  Ausgabedatei, außer bei vm erforderlich\n"
        "  -c, --nur-objekt      Bei --backend x64 nur relokierbare Objektdatei (.obj/.o) erzeugen\n"
        "      --bib             Bei --backend x64 eine gemeinsame C-Bibliothek (.dll + .lib / .so) erzeugen\n"
        "      --dekl <Pfad.h>   C-Header mit Prototypen und Strukturen für alle #export-Routinen schreiben\n"
        "      --ziel <Ziel>     Zielplattform: windows (win64) oder linux (sysv) (Standard: Host);\n"
        "                        web (Erkunder) nur für die VM im Playground und mit --check\n"
        "      --modus <Modus>   Sicherheitsprofil: debug (Standard), sicher, schnell, klein\n"
        "      --opt <Stufe>     IR-Optimierung: 0, 1, 2, s (Standard: abgeleitet aus --modus)\n"
        "      --ir              Typisierte SSA-IR ausgeben\n"
        "      --asb             Abstrakten Syntaxbaum (ASB) ausgeben\n"
        "      --check           Nur prüfen (Lexer, Parser, Semantik, Comptime, IR-Verifier)\n"
        "      --ohne-fremd      Nie fremden Code ausführen (»--check« tut das ohnehin nicht)\n"
        "      --erweiterungen <Ordner>\n"
        "                        Dort zuerst nach den Erweiterungen aus »#erweiterung« suchen; mehrfach möglich\n"
        "      --ohne-erweiterungen\n"
        "                        Keine Erweiterung laden; eine Datei, die eine braucht, ist dann ein Fehler\n"
        "      --ohne-sw         Keine Selbstwahrnehmung zur Laufzeit (»Selbst/Info« nur noch in »#!«)\n"
        "      --ohne-jit        Die VM nur interpretieren lassen (ohne Maschinencode für häufige Routinen)\n"
        "      --datenrennen     Die VM sucht Datenrennen zwischen Fäden und Fasern und meldet beide Stellen (viel langsamer);\n"
        "                        findet sie eines, ist der Rückgabewert 1\n"
        "      --inspektion      Ohne Optimierung übersetzen: jede Variable behält ihren Platz (für den Inspektor)\n"
        "                        Mit --backend x64 zusätzlich Zeilen, Variablen und Typen für Visual Studio, gdb und lldb\n"
        "      --ereignisse      Pipeline-Ereignisse mit Zeitstempel protokollieren\n"
        "      --zeit            Ausführungszeit in Millisekunden ausgeben\n"
        "      --profil          Nach dem Lauf in der VM die Routinen mit der längsten Ausführungszeit ausgeben\n"
        "      --programmparameter <Datei:Name=Wert>\n"
        "                        Ein #programmparameter setzen, z. B. std/json.sss:PROTOKOLL=wahr; mehrfach möglich\n"
        "  -v, --version         Version anzeigen\n"
        "  -h, --hilfe           Diese Hilfe anzeigen\n");
}

static void
sss_diagnosen_ausgeben(SPF_diagnostik_t* diag, FILE* ausgabe)
{
    if (diag == NULL)
    {
        return;
    }

    spf_diagnostik_sortieren(diag);
    g32 anz = bis_feld_anzahl(diag->meldungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        spf_diagnostik_meldung_ausgeben(*m, ausgabe);
    }
}

static void
sss_melden(void* kontext, SPF_meldung_t* meldung)
{
    (void)kontext;
    spf_diagnostik_meldung_ausgeben(*meldung, stderr);
}

static int
sss_syntaxdatei_erzeugen(BIS_betriebssystem_t* bs, DST_kmd_t* kmd)
{
    const char* ziel = dst_kmd_wert(kmd, "syntax");
    w32 ist_vim = (strcmp(ziel, "vim") == 0 || strcmp(ziel, "nvim") == 0);
    w32 ist_json = (strcmp(ziel, "json") == 0);
    if (!ist_vim && !ist_json)
    {
        fprintf(stderr, "Fehler: Unbekanntes Syntax-Ziel '%s' (erlaubt: vim, nvim, json).\n", ziel);
        return 1;
    }

    char* pfad = dst_kmd_gesetzt(kmd, "o") ? dst_kmd_wert(kmd, "o") : dst_kmd_wert(kmd, "ausgabe");

    BIS_json_schreiber_t puffer;
    bis_json_schreiber_init(&puffer, *bs);
    if (ist_json)
    {
        spf_syntaxdatei_json(&puffer);
    }
    else
    {
        spf_syntaxdatei_vim(&puffer);
    }
    BIS_text_t inhalt = bis_json_schreiber_text(&puffer);

    int rückgabe_code = 0;
    if (pfad != NULL && pfad[0] != '\0')
    {
        if (!bis_bs_datei_schreiben(bs, bis_text(pfad), inhalt))
        {
            fprintf(stderr, "Fehler: Syntaxdatei '%s' konnte nicht geschrieben werden.\n", pfad);
            rückgabe_code = 1;
        }
    }
    else if (fwrite(inhalt.daten, 1, (size_t)inhalt.größe, stdout) != (size_t)inhalt.größe)
    {
        rückgabe_code = 1;
    }

    bis_json_schreiber_zerstören(&puffer);
    return rückgabe_code;
}

// Meldet das Ende eines VM-Laufs und liefert den Rückgabewert des Prozesses
static int
sss_lauf_melden(SPF_schöpfer_t* schöpfer, SPF_backend_ergebnis_t lauf)
{
    if (lauf.erfolgreich)
    {
        fprintf(stdout, "\nErgebnis: %lld\n", (long long)lauf.rückgabe_ganz);
        return 0;
    }
    if (!spf_schöpfer_ist_abgebrochen(schöpfer) && !lauf.panik_gesteuert)
    {
        fflush(stdout); // die Ausgabe des Programms steht vor der Meldung
        spf_vm_fehler_ausgeben(lauf.fehler_text, lauf.fehler_stelle, stderr);
    }
    return 1;
}

#define SSS_PROFIL_SPITZE 20 // wie STATISTIK_SPITZE_LAUF in d/std/ersteller_statistik.sss
#define SSS_NS_JE_MS      1000000.0

// Eine Nachkommastelle mit Komma, wie std/format.sss
static void
sss_zahl_ausgeben(d64 wert, g32 breite, const char* einheit)
{
    char zahl[32];
    snprintf(zahl, sizeof(zahl), "%*.1f", breite, wert);
    char* punkt = strchr(zahl, '.');
    if (punkt != NULL)
    {
        *punkt = ',';
    }
    fprintf(stdout, "%s %s", zahl, einheit);
}

// Dieselbe Rangliste wie `Statistik/GibLauf` in d/std/ersteller_statistik.sss
static void
sss_profil_ausgeben(const SPF_profil_t* profil)
{
    if (profil->proben == 0)
    {
        fprintf(stdout, "Profil: Der Lauf war zu kurz, um etwas zu messen.\n");
        return;
    }
    fprintf(stdout, "Ausführungszeit je Routine (");
    sss_zahl_ausgeben((d64)profil->gemessen_ns / SSS_NS_JE_MS, 0, "ms");
    fprintf(stdout, " in %llu Proben, die %d längsten nach Eigenzeit):\n",
        (unsigned long long)profil->proben, SSS_PROFIL_SPITZE);
    fprintf(stdout, "        Eigen                Gesamt\n");
    d64 hundertstel = (d64)profil->gemessen_ns / 100.0;
    for (g32 i = 0; i < profil->anzahl && i < SSS_PROFIL_SPITZE; ++i)
    {
        const SPF_profil_eintrag_t* e = &profil->einträge[i];
        fprintf(stdout, "  ");
        sss_zahl_ausgeben((d64)e->eigen_ns / SSS_NS_JE_MS, 9, "ms ");
        sss_zahl_ausgeben((d64)e->eigen_ns / hundertstel, 5, "%  ");
        sss_zahl_ausgeben((d64)e->gesamt_ns / SSS_NS_JE_MS, 9, "ms ");
        sss_zahl_ausgeben((d64)e->gesamt_ns / hundertstel, 5, "%  ");
        fprintf(stdout, "%.*s%s\n", (int)e->name.größe, e->name.daten, e->ist_fremd ? " (fremd)" : "");
    }
}

#if defined(__wasm__)
// Im Erkunder darf ein Programm nicht blockieren. Wartet es, verlässt `web_unterbrechen` das Modul mitten in
// `main` (der Wirt wirft eine Ausnahme), und der Wirt ruft später `sss_fortsetzen`. Der C-Stapel von `main`
// bleibt dabei stehen, darum gelten die Zeiger hier weiter.
__attribute__((import_module("sss_erkunder"), import_name("unterbrechen"), noreturn)) extern void
web_unterbrechen(void);

static struct
{
    SPF_schöpfer_t* schöpfer;
    const SPF_bau_ergebnis_t* bau;
    SPF_vm_halt_t* halt;
} sss_angehalten;

// `wert` ist das Ergebnis des Rufs, der angehalten hat. Liefert 1, wenn das Programm wieder wartet; am Ende
// kehrt es nicht zurück, sondern beendet das Modul mit dem Rückgabewert.
__attribute__((export_name("sss_fortsetzen"))) g32
sss_fortsetzen(n64 wert)
{
    SPF_backend_ergebnis_t lauf = spf_bau_fortsetzen(
        sss_angehalten.schöpfer, sss_angehalten.bau, sss_angehalten.halt, wert);
    if (lauf.halt != NULL)
    {
        fflush(stdout);
        return 1;
    }
    exit(sss_lauf_melden(sss_angehalten.schöpfer, lauf));
}
#endif

static const char*
sss_ereignis_art_name(n32 art)
{
    switch (art)
    {
        case SPF_EREIGNIS_ART_LEX_ANALYSE_BEGONNEN:      return "LEX_BEGONNEN";
        case SPF_EREIGNIS_ART_LEX_ANALYSE_BEENDET:       return "LEX_BEENDET";
        case SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEGONNEN:   return "SYNTAX_BEGONNEN";
        case SPF_EREIGNIS_ART_SYNTAX_ANALYSE_BEENDET:    return "SYNTAX_BEENDET";
        case SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEGONNEN: return "SEMANTIK_BEGONNEN";
        case SPF_EREIGNIS_ART_SEMANTIK_ANALYSE_BEENDET:  return "SEMANTIK_BEENDET";
        case SPF_EREIGNIS_ART_COMPTIME_BEGONNEN:         return "COMPTIME_BEGONNEN";
        case SPF_EREIGNIS_ART_COMPTIME_BEENDET:          return "COMPTIME_BEENDET";
        case SPF_EREIGNIS_ART_IR_GENERIERUNG_BEGONNEN:   return "IR_BEGONNEN";
        case SPF_EREIGNIS_ART_IR_GENERIERUNG_BEENDET:    return "IR_BEENDET";
        case SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEGONNEN:   return "OPT_BEGONNEN";
        case SPF_EREIGNIS_ART_IR_OPTIMIERUNG_BEENDET:    return "OPT_BEENDET";
        case SPF_EREIGNIS_ART_AUSFÜHRUNG_BEGONNEN:       return "AUSFUEHRUNG_BEGONNEN";
        case SPF_EREIGNIS_ART_AUSFÜHRUNG_BEENDET:        return "AUSFUEHRUNG_BEENDET";
        case SPF_EREIGNIS_ART_DIAGNOSE_GEMELDET:         return "DIAGNOSE";
        case SPF_EREIGNIS_ART_QUELLTEXT_EINGESPEIST:     return "QUELLTEXT_EINGESPEIST";
        case SPF_EREIGNIS_ART_BACKEND_BEGONNEN:          return "BACKEND_BEGONNEN";
        case SPF_EREIGNIS_ART_BACKEND_BEENDET:           return "BACKEND_BEENDET";
        case SPF_EREIGNIS_ART_LINKEN_BEGONNEN:           return "LINKEN_BEGONNEN";
        case SPF_EREIGNIS_ART_LINKEN_BEENDET:            return "LINKEN_BEENDET";
        default:                                         return NULL;
    }
}

static SPF_ereignis_antwort_e
sss_cli_ereignis_protokoll(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SPF_ereignis_t* ereignis,
    void* kontext)
{
    (void)speicher;
    (void)schöpfer;
    if (ereignis == NULL || kontext == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    const char* name = sss_ereignis_art_name(ereignis->art);
    if (name == NULL)
    {
        return SPF_EREIGNIS_ANTWORT_WEITER;
    }

    n64 start_ns = *(const n64*)kontext;
    d64 delta_ms = bis_bs_zeit_differenz_ms(start_ns, ereignis->zeitstempel_ns);
    fprintf(stdout, "[Ereignis +%7.3f ms] %-20s (%.*s)\n",
        delta_ms,
        name,
        (int)ereignis->quelle.größe,
        ereignis->quelle.daten != NULL ? ereignis->quelle.daten : "");
    return SPF_EREIGNIS_ANTWORT_WEITER;
}

// Entnimmt `argv` jedes Vorkommen eines Schalters mit Wert (»--name wert« oder »--name=wert«) und liefert die Werte:
// Der allgemeine Leser der Kommandozeile behält je Schalter nur einen
static g32
sss_schalter_entnehmen(
    BIS_speicher_t* speicher, const char* schalter, int* argc, char* argv[], int* eigene, char*** werte)
{
    *werte = speicher->Anfordern(speicher, (g64)(*argc + 1) * (g64)sizeof(char*));
    g32 anzahl = 0;
    int ziel = 1;
    int grenze = *eigene;
    size_t länge = strlen(schalter);
    for (int i = 1; i < *argc; ++i)
    {
        w32 ist_schalter = i < grenze && strncmp(argv[i], schalter, länge) == 0
            && (argv[i][länge] == '\0' || argv[i][länge] == '=');
        if (!ist_schalter)
        {
            argv[ziel++] = argv[i];
            continue;
        }
        *eigene -= argv[i][länge] == '=' || i + 1 >= grenze ? 1 : 2;
        (*werte)[anzahl++] = argv[i][länge] == '=' ? argv[i] + länge + 1 : i + 1 < grenze ? argv[++i] : "";
    }
    *argc = ziel;
    return anzahl;
}

// Jedes »--programmparameter Datei:Name=Wert«. Liefert -1 nach einem Fehler (gemeldet)
static g32
sss_programmparameter_lesen(
    BIS_speicher_t* speicher, int* argc, char* argv[], int* eigene, SPF_programmparameter_angabe_t** erg)
{
    char** angaben = NULL;
    g32 anzahl = sss_schalter_entnehmen(speicher, "--programmparameter", argc, argv, eigene, &angaben);
    *erg = speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(SPF_programmparameter_angabe_t));
    for (g32 i = 0; i < anzahl; ++i)
    {
        char* angabe = angaben[i];
        // Der Pfad darf ein Laufwerk nennen (C:/…), der Wert beliebige Zeichen: es zählt der letzte ':' vor dem '='
        char* gleich = strchr(angabe, '=');
        char* trenner = NULL;
        for (char* z = angabe; gleich != NULL && z < gleich; ++z)
        {
            trenner = *z == ':' ? z : trenner;
        }
        if (trenner == NULL || trenner == angabe || trenner + 1 == gleich)
        {
            fprintf(stderr, "Fehler: --programmparameter erwartet Datei:Name=Wert, z. B. std/json.sss:PROTOKOLL=wahr.\n");
            return -1;
        }
        *trenner = '\0';
        *gleich = '\0';
        (*erg)[i] = (SPF_programmparameter_angabe_t){
            .datei = bis_text(angabe),
            .arbeitspfad = bis_text(angabe),
            .name = bis_text(trenner + 1),
            .wert = bis_text(gleich + 1),
        };
    }
    return anzahl;
}

int
main(int argc, char* argv[])
{
    bis_bs_argumente_utf8(&argc, &argv);

    BIS_betriebssystem_t bs = bis_bs();
    bis_bs_konsole_init(&bs);

    n64 start_ns = bis_bs_zeit_ns(&bs);

    BIS_speicher_t pspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fspeicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    SPF_schöpfer_t schöpfer = spf_schöpfer(&pspeicher, &fspeicher, bs);

    DST_kmd_t kmd = {0};
    dst_kmd_marke(&kmd, "r");
    dst_kmd_marke(&kmd, "repl");
    dst_kmd_marke(&kmd, "lsp");
    dst_kmd_marke(&kmd, "ir");
    dst_kmd_marke(&kmd, "asb");
    dst_kmd_marke(&kmd, "check");
    dst_kmd_marke(&kmd, "ohne-fremd");
    dst_kmd_marke(&kmd, "ohne-verlauf");
    dst_kmd_marke(&kmd, "ohne-erweiterungen");
    dst_kmd_marke(&kmd, "ohne-sw");
    dst_kmd_marke(&kmd, "ohne-jit");
    dst_kmd_marke(&kmd, "datenrennen");
    dst_kmd_marke(&kmd, "inspektion");
    dst_kmd_marke(&kmd, "c");
    dst_kmd_marke(&kmd, "nur-objekt");
    dst_kmd_marke(&kmd, "bib");
    dst_kmd_marke(&kmd, "ereignisse");
    dst_kmd_marke(&kmd, "zeit");
    dst_kmd_marke(&kmd, "profil");
    dst_kmd_marke(&kmd, "h");
    dst_kmd_marke(&kmd, "hilfe");
    dst_kmd_marke(&kmd, "v");
    dst_kmd_marke(&kmd, "version");
    dst_kmd_param(&kmd, "s", "Ausführen");
    dst_kmd_param(&kmd, "start", "Ausführen");
    dst_kmd_param(&kmd, "backend", "vm");
    dst_kmd_param(&kmd, "o", "");
    dst_kmd_param(&kmd, "ausgabe", "");
    dst_kmd_param(&kmd, "ziel", "");
    dst_kmd_param(&kmd, "modus", "debug");
    dst_kmd_param(&kmd, "opt", "");
    dst_kmd_param(&kmd, "threads", "1");
    dst_kmd_param(&kmd, "syntax", "");
    dst_kmd_param(&kmd, "dekl", "");

    // Alles hinter »--« gehört dem Programm, nicht dem Ersteller
    int eigene = argc;
    for (int i = 1; i < argc; ++i)
    {
        if (strcmp(argv[i], "--") == 0)
        {
            eigene = i;
            break;
        }
    }
    SPF_programmparameter_angabe_t* programmparameter = NULL;
    g32 programmparameter_anzahl =
        sss_programmparameter_lesen(&pspeicher, &argc, argv, &eigene, &programmparameter);
    if (programmparameter_anzahl < 0)
    {
        bis_speicher_arena_zerstören(&fspeicher);
        bis_speicher_arena_zerstören(&pspeicher);
        return 1;
    }
    char** erweiterungsordner = NULL;
    g32 erweiterungsordner_anzahl =
        sss_schalter_entnehmen(&pspeicher, "--erweiterungen", &argc, argv, &eigene, &erweiterungsordner);
    char** durchläufe = NULL;
    g32 durchläufe_anzahl = sss_schalter_entnehmen(&pspeicher, "--durchlauf", &argc, argv, &eigene, &durchläufe);
    dst_kmd_einlesen(&kmd, eigene, argv);

    g32 fäden = 1;
    if (dst_kmd_gesetzt(&kmd, "threads"))
    {
        char* f_str = dst_kmd_wert(&kmd, "threads");
        if (f_str != NULL && f_str[0] != '\0')
        {
            fäden = (g32)strtol(f_str, NULL, 10);
            if (fäden < 0) fäden = 1;
        }
    }

    BIS_pool_t* pool = NULL;
    if (fäden != 1)
    {
        pool = bis_pool_erstellen(&pspeicher);
        bis_pool_init(&pspeicher, pool, fäden);
        spf_schöpfer_pool_setzen(&schöpfer, pool);
    }

    SPF_ereignis_empfänger_t cli_ev_emp = {
        .name = bis_text("cli_protokoll"),
        .EreignisVerarbeiten = sss_cli_ereignis_protokoll,
        .kontext = &start_ns,
    };
    if (dst_kmd_gesetzt(&kmd, "ereignisse"))
    {
        spf_ereignis_empfänger_abo(&pspeicher, &schöpfer, &cli_ev_emp);
    }

    if (dst_kmd_gesetzt(&kmd, "h") || dst_kmd_gesetzt(&kmd, "hilfe"))
    {
        sss_hilfe_ausgeben();
        bis_speicher_arena_zerstören(&fspeicher);
        bis_speicher_arena_zerstören(&pspeicher);
        return 0;
    }

    if (dst_kmd_gesetzt(&kmd, "v") || dst_kmd_gesetzt(&kmd, "version"))
    {
        fprintf(stdout, "sss %s\n", SPF_VERSION);
        bis_speicher_arena_zerstören(&fspeicher);
        bis_speicher_arena_zerstören(&pspeicher);
        return 0;
    }

    int rückgabe_code = 0;
    // Im Erkunder bleibt es NULL: dort lässt sich keine Bibliothek laden
    SPF_erweiterungen_t* erweiterungen = NULL;
#if !defined(__wasm__)
    erweiterungen = spf_erweiterungen_erstellen(&pspeicher);
    spf_erweiterungen_init(erweiterungen, bs);
    erweiterungen->abgeschaltet = dst_kmd_gesetzt(&kmd, "ohne-erweiterungen");
#endif
    for (g32 i = 0; erweiterungen != NULL && i < erweiterungsordner_anzahl; ++i)
    {
        spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text(erweiterungsordner[i]));
    }
    if (erweiterungen != NULL)
    {
        spf_erweiterungen_standardordner_hinzufügen(erweiterungen);
    }
    schöpfer.erweiterungen = erweiterungen;
    // Erlaubnis für fremden Code; bleibt bei »--check« und »--ohne-fremd« NULL
    SPF_fremd_t* fremd_erlaubnis = NULL;
    SPF_werkbank_dienst_t* werkbank = NULL;

    // Wie das Ziel muss auch das vor dem Einlesen feststehen (`#wenn SELBSTWAHRNEHMUNG`)
    schöpfer.ohne_sw = dst_kmd_gesetzt(&kmd, "ohne-sw");

    // Auch der Sicherheitsmodus (`#wenn SICHERHEITSMODUS`)
    if (dst_kmd_gesetzt(&kmd, "modus"))
    {
        char* modus_str = dst_kmd_wert(&kmd, "modus");
        if (modus_str != NULL)
        {
            if (strcmp(modus_str, "sicher") == 0 || strcmp(modus_str, "ReleaseSicher") == 0)
            {
                schöpfer.sicherheits_modus = SPF_SICHERHEIT_RELEASE_SICHER;
            }
            else if (strcmp(modus_str, "schnell") == 0 || strcmp(modus_str, "ReleaseSchnell") == 0)
            {
                schöpfer.sicherheits_modus = SPF_SICHERHEIT_RELEASE_SCHNELL;
            }
            else if (strcmp(modus_str, "klein") == 0 || strcmp(modus_str, "ReleaseKlein") == 0)
            {
                schöpfer.sicherheits_modus = SPF_SICHERHEIT_RELEASE_KLEIN;
            }
        }
    }

    // Die Zielplattform muss vor dem Einlesen feststehen (`#wenn`)
    if (dst_kmd_gesetzt(&kmd, "ziel"))
    {
        char* z_str = dst_kmd_wert(&kmd, "ziel");
        if (z_str != NULL && (strcmp(z_str, "linux") == 0 || strcmp(z_str, "sysv") == 0 ||
                              strcmp(z_str, "elf") == 0 || strcmp(z_str, "elf64") == 0))
        {
            schöpfer.ziel_sysv = true;
            schöpfer.ziel_web = false;
        }
        else if (z_str != NULL && strcmp(z_str, "web") == 0)
        {
            schöpfer.ziel_sysv = true;
            schöpfer.ziel_web = true;
        }
        else if (z_str != NULL && (strcmp(z_str, "windows") == 0 || strcmp(z_str, "win64") == 0 ||
                                   strcmp(z_str, "coff") == 0))
        {
            schöpfer.ziel_sysv = false;
            schöpfer.ziel_web = false;
        }
        else if (z_str != NULL && z_str[0] != '\0')
        {
            fprintf(stderr, "Fehler: Unbekanntes Ziel '%s' (erlaubt: windows, linux, web, win64, sysv).\n", z_str);
            rückgabe_code = 1;
            goto aufräumen;
        }
    }

    if (dst_kmd_gesetzt(&kmd, "syntax"))
    {
        rückgabe_code = sss_syntaxdatei_erzeugen(&bs, &kmd);
        goto aufräumen;
    }

    if (dst_kmd_gesetzt(&kmd, "lsp"))
    {
        SPF_lsp_server_t* lsp = spf_lsp_server_erstellen(&pspeicher);
        spf_lsp_server_init(lsp, bs, fäden);
        lsp->erweiterungen = erweiterungen;
        rückgabe_code = spf_lsp_stdio_schleife(lsp, stdin, stdout);
        spf_lsp_server_zerstören(lsp);
        goto aufräumen;
    }

    if (dst_kmd_freie_werte_anzahl(&kmd) > 0 && strcmp(dst_kmd_freier_wert(&kmd, 0), "inspizieren") == 0)
    {
        SPF_inspektor_vorgabe_t vorgabe = {
            .programm = dst_kmd_freie_werte_anzahl(&kmd) > 1 ? dst_kmd_freier_wert(&kmd, 1) : NULL,
            .ohne_fremd = dst_kmd_gesetzt(&kmd, "ohne-fremd"),
            .sicherheits_modus = schöpfer.sicherheits_modus,
            .erweiterungen = erweiterungen,
        };
        rückgabe_code = spf_inspektor_stdio(bs, &vorgabe);
        goto aufräumen;
    }

    if (dst_kmd_gesetzt(&kmd, "r") || dst_kmd_gesetzt(&kmd, "repl"))
    {
        SPF_repl_t* repl = spf_repl_erstellen(&pspeicher);
        spf_repl_init(&pspeicher, &fspeicher, bs, repl);
        repl->erweiterungen = erweiterungen;
        if (!dst_kmd_gesetzt(&kmd, "ohne-fremd"))
        {
            fremd_erlaubnis = spf_fremd_erstellen(&pspeicher);
            repl->fremd = fremd_erlaubnis;
            repl->ziel_sysv = schöpfer.ziel_sysv;
            repl->ziel_web = schöpfer.ziel_web;
        }
        if (dst_kmd_gesetzt(&kmd, "ir"))
        {
            repl->zeige_ir = true;
        }

        fprintf(stdout, "SSS REPL (Bytecode-VM) - Tippe :hilfe für Befehle, :ende zum Beenden.\n");
        fflush(stdout);
        w32 im_terminal = spf_repl_terminal(repl, !dst_kmd_gesetzt(&kmd, "ohne-verlauf"));
        char zeile_puffer[4096];
        w32 fortsetzung = false;
        while (!im_terminal && !repl->beenden)
        {
            fprintf(stdout, fortsetzung ? ".. " : ">> ");
            fflush(stdout);
            if (!bis_bs_konsole_zeile_lesen(&bs, zeile_puffer, (g64)sizeof(zeile_puffer), NULL))
            {
                break;
            }
            fortsetzung = spf_repl_zeile_ausführen(repl, bis_text(zeile_puffer), stdout, NULL).unvollständig;
        }
        if (!repl->beenden)
        {
            spf_repl_abschließen(repl, stdout, NULL);
        }
        spf_repl_freigeben(repl);
    }
    else
    {
        if (dst_kmd_freie_werte_anzahl(&kmd) == 0)
        {
            fprintf(stderr, "Fehler: es wurde keine Datei übergeben.\n");
            sss_hilfe_ausgeben();
            rückgabe_code = 1;
            goto aufräumen;
        }

        // Paralleles Multi-Datei-Prüfen (Stufe 1: pro Datei Lexen/Parsen), wenn mehrere Dateien übergeben wurden
        g32 freie_anzahl = dst_kmd_freie_werte_anzahl(&kmd);
        if (freie_anzahl > 1 && dst_kmd_gesetzt(&kmd, "check"))
        {
            SPF_datei_eingabe_t* eingaben = (SPF_datei_eingabe_t*)pspeicher.Anfordern(
                &pspeicher, (g64)freie_anzahl * (g64)sizeof(SPF_datei_eingabe_t));
            SPF_datei_ergebnis_t* ergebnisse = (SPF_datei_ergebnis_t*)pspeicher.Anfordern(
                &pspeicher, (g64)freie_anzahl * (g64)sizeof(SPF_datei_ergebnis_t));
            SPF_diagnostik_t* gesamt_diag = spf_diagnostik(&pspeicher);

            for (g32 i = 0; i < freie_anzahl; ++i)
            {
                eingaben[i].dateiname = bis_text(dst_kmd_freier_wert(&kmd, i));
                eingaben[i].inhalt = bis_text("");
                eingaben[i].hat_inhalt = false;
            }

            w32 alle_ok = spf_parallel_dateien_parsen(
                &pspeicher, &schöpfer, pool, eingaben, freie_anzahl, ergebnisse, gesamt_diag);
            if (!alle_ok || spf_diagnostik_hat_fehler(*gesamt_diag))
            {
                sss_diagnosen_ausgeben(gesamt_diag, stderr);
                spf_parallel_datei_ergebnisse_freigeben(ergebnisse, freie_anzahl);
                rückgabe_code = 1;
                goto aufräumen;
            }

            spf_parallel_datei_ergebnisse_freigeben(ergebnisse, freie_anzahl);
            fprintf(stdout, "Prüfung erfolgreich (%d Dateien, 0 Fehler).\n", freie_anzahl);
            goto aufräumen;
        }

        BIS_text_t dateiname = bis_text(dst_kmd_freier_wert(&kmd, 0));
        char* dekl_pfad = dst_kmd_gesetzt(&kmd, "dekl") ? dst_kmd_wert(&kmd, "dekl") : "";
        w32 hat_dekl = dst_kmd_gesetzt(&kmd, "dekl");
        if (hat_dekl && (dekl_pfad == NULL || dekl_pfad[0] == '\0'))
        {
            fprintf(stderr, "Fehler: --dekl erfordert einen Dateipfad (z. B. --dekl bibliothek.h).\n");
            rückgabe_code = 1;
            goto aufräumen;
        }

        char* start_name = "Ausführen";
        if (dst_kmd_gesetzt(&kmd, "start"))
        {
            start_name = dst_kmd_wert(&kmd, "start");
        }
        else if (dst_kmd_gesetzt(&kmd, "s"))
        {
            start_name = dst_kmd_wert(&kmd, "s");
        }

        g32 opt_stufe = -1; // aus »--modus«
        if (dst_kmd_gesetzt(&kmd, "opt"))
        {
            char* opt_str = dst_kmd_wert(&kmd, "opt");
            if (opt_str != NULL)
            {
                if (strcmp(opt_str, "0") == 0 || strcmp(opt_str, "O0") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_O0;
                }
                else if (strcmp(opt_str, "1") == 0 || strcmp(opt_str, "O1") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_O1;
                }
                else if (strcmp(opt_str, "2") == 0 || strcmp(opt_str, "O2") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_O2;
                }
                else if (strcmp(opt_str, "s") == 0 || strcmp(opt_str, "Os") == 0)
                {
                    opt_stufe = SPF_OPT_STUFE_OS;
                }
            }
        }

        // Was es für Backends gibt, weiß spf/bau.c
        const char* backend = dst_kmd_gesetzt(&kmd, "backend") ? dst_kmd_wert(&kmd, "backend") : NULL;
        if (backend != NULL && strcmp(backend, "vm") != 0 && dst_kmd_gesetzt(&kmd, "datenrennen"))
        {
            fprintf(stderr, "Fehler: »--datenrennen« gibt es nur für die VM, nicht mit »--backend %s«.\n", backend);
            rückgabe_code = 1;
            goto aufräumen;
        }
        char* ausgabe_pfad = "";
        if (dst_kmd_gesetzt(&kmd, "o"))
        {
            ausgabe_pfad = dst_kmd_wert(&kmd, "o");
        }
        else if (dst_kmd_gesetzt(&kmd, "ausgabe"))
        {
            ausgabe_pfad = dst_kmd_wert(&kmd, "ausgabe");
        }

        if (!dst_kmd_gesetzt(&kmd, "check") && !dst_kmd_gesetzt(&kmd, "ohne-fremd"))
        {
            fremd_erlaubnis = spf_fremd_erstellen(schöpfer.pspeicher);
        }
        // Wie nativ: zuerst der Programmname (hier die Quelldatei), dann die Argumente hinter »--«
        const char* programm = dst_kmd_freier_wert(&kmd, 0);
        size_t block_größe = strlen(programm) + 1;
        for (int i = eigene + 1; i < argc; ++i)
        {
            block_größe += strlen(argv[i]) + 1;
        }
        BIS_text_t block = {.größe = (g64)block_größe, .länge = (g64)block_größe};
        block.daten = pspeicher.Anfordern(&pspeicher, block.größe);
        size_t stelle = strlen(programm) + 1;
        memcpy(block.daten, programm, stelle);
        for (int i = eigene + 1; i < argc; ++i)
        {
            size_t n = strlen(argv[i]) + 1;
            memcpy(block.daten + stelle, argv[i], n);
            stelle += n;
        }

        werkbank = spf_werkbank_dienst_erstellen(schöpfer.pspeicher);
        spf_werkbank_dienst_init(schöpfer.pspeicher, werkbank, bs, stdout, stderr);
        werkbank->erweiterungen = erweiterungen;

        SPF_profil_t profil = {0};
        // Die Standardwerkbank: der Lauf der Kommandozeile
        SPF_bau_einstellungen_t einstellungen = {
            .start = start_name,
            .backend = backend,
            .durchläufe = (const char* const*)durchläufe,
            .durchläufe_anzahl = durchläufe_anzahl,
            .ziel_gesetzt = dst_kmd_gesetzt(&kmd, "ziel"), // oben geprüft und im Schöpfer festgehalten
            .ausgabe = ausgabe_pfad,
            .nur_objekt = dst_kmd_gesetzt(&kmd, "c") || dst_kmd_gesetzt(&kmd, "nur-objekt"),
            .bib = dst_kmd_gesetzt(&kmd, "bib"),
            .dekl = hat_dekl ? dekl_pfad : NULL,
            .nur_prüfen = dst_kmd_gesetzt(&kmd, "check"),
            .programmparameter = programmparameter,
            .programmparameter_anzahl = programmparameter_anzahl,
            .opt = opt_stufe,
            .asb_ausgabe = dst_kmd_gesetzt(&kmd, "asb") ? stdout : NULL,
            .ir_ausgabe = dst_kmd_gesetzt(&kmd, "ir") ? stdout : NULL,
            .programm_ausgabe = stdout,
            .argumente = block,
            .ohne_jit = dst_kmd_gesetzt(&kmd, "ohne-jit"),
            .datenrennen = dst_kmd_gesetzt(&kmd, "datenrennen"),
            .profil = dst_kmd_gesetzt(&kmd, "profil") ? &profil : NULL,
            .inspektion = dst_kmd_gesetzt(&kmd, "inspektion"),
            .fremd = fremd_erlaubnis,
            .werkbank = &werkbank->dienst,
            .Melden = sss_melden,
        };

        SPF_bau_ergebnis_t erg = spf_bau_übersetzen(&schöpfer, &einstellungen, dateiname, NULL);
        if (erg.dekl_geschrieben)
        {
            fprintf(stdout, "C-Header erstellt: %s\n", dekl_pfad);
        }
        switch (erg.art)
        {
            case SPF_BAU_FEHLER:
                if (erg.meldung.größe > 0)
                {
                    fprintf(stderr, "Fehler: %.*s\n", (int)erg.meldung.größe, erg.meldung.daten);
                }
                rückgabe_code = 1;
                break;
            case SPF_BAU_GEPRÜFT:
                if (erg.backend != NULL && strcmp(erg.backend, "x64") == 0)
                {
                    fprintf(stdout, "Prüfung erfolgreich (0 Fehler, x64-Backend: %u Bytes Code).\n", (unsigned)erg.bytes);
                }
                else if (erg.backend != NULL)
                {
                    fprintf(stdout, "Prüfung erfolgreich (0 Fehler, Backend »%s«).\n", erg.backend);
                }
                else
                {
                    fprintf(stdout, "Pruefung erfolgreich (0 Fehler).\n");
                }
                break;
            case SPF_BAU_OBJEKT:
                fprintf(stdout, "Objektdatei erstellt: %s (%llu Bytes)\n", ausgabe_pfad, (unsigned long long)erg.bytes);
                break;
            case SPF_BAU_BIBLIOTHEK:
                fprintf(stdout, "Bibliothek erstellt: %s\n", ausgabe_pfad);
                break;
            case SPF_BAU_PROGRAMM:
                fprintf(stdout, "Ausführbare Datei erstellt: %s\n", ausgabe_pfad);
                break;
            case SPF_BAU_DATEI:
                fprintf(stdout, "Datei erstellt: %s (%llu Bytes)\n", ausgabe_pfad, (unsigned long long)erg.bytes);
                break;
            case SPF_BAU_DEKL:
                break;
            case SPF_BAU_BEREIT:
            {
                fprintf(stdout, "\n--- Ausführung ---\n");
                SPF_backend_ergebnis_t lauf = spf_bau_ausführen(&schöpfer, &einstellungen, &erg, true);
#if defined(__wasm__)
                if (lauf.halt != NULL)
                {
                    sss_angehalten.schöpfer = &schöpfer;
                    sss_angehalten.bau = &erg;
                    sss_angehalten.halt = lauf.halt;
                    fflush(stdout);
                    web_unterbrechen();
                }
#endif
                rückgabe_code = sss_lauf_melden(&schöpfer, lauf);
                if (einstellungen.profil != NULL)
                {
                    sss_profil_ausgeben(&profil);
                }
                if (einstellungen.datenrennen && lauf.erfolgreich)
                {
                    if (lauf.datenrennen > 0)
                    {
                        fprintf(stdout, "Datenrennen gefunden: %llu\n", (unsigned long long)lauf.datenrennen);
                        rückgabe_code = 1;
                    }
                    else
                    {
                        fprintf(stdout, "Keine Datenrennen gefunden.\n");
                    }
                    if (lauf.datenrennen_unvollständig)
                    {
                        fprintf(stdout, "Der Speicher reichte nicht, um bis zum Ende zu prüfen.\n");
                        rückgabe_code = 1;
                    }
                    if (lauf.datenrennen_geteilt)
                    {
                        fprintf(stdout, "Mehr als 1000 Fäden und Fasern liefen zugleich: "
                            "Datenrennen zwischen einigen davon können fehlen.\n");
                    }
                }
            } break;
        }
    }

aufräumen:
    spf_werkbank_dienst_freigeben(werkbank);
    spf_fremd_freigeben(fremd_erlaubnis);
    spf_erweiterungen_freigeben(erweiterungen);
    if (pool != NULL)
    {
        bis_pool_zerstören(pool);
    }
    if (dst_kmd_gesetzt(&kmd, "zeit"))
    {
        n64 ende_ns = bis_bs_zeit_ns(&bs);
        fprintf(stdout, "Zeit: %.3f ms\n", bis_bs_zeit_differenz_ms(start_ns, ende_ns));
    }
    bis_speicher_arena_zerstören(&fspeicher);
    bis_speicher_arena_zerstören(&pspeicher);
    return rückgabe_code;
}
