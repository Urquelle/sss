// Verteilt die Prüfungen auf Prozesse: qs startet sich je Auftrag selbst, ein Absturz trifft nur diesen.
//
//   qs                       alles, nebeneinander
//   qs --nur <Text>          nur Abschnitte oder Prüfungen, deren Name den Text enthält; mehrfach erlaubt
//   qs --gleichzeitig <N>    höchstens N Aufträge nebeneinander
//   qs --nacheinander        alles in diesem Prozess (für den Inspektor)
//   qs --zeiten              zusätzlich die längsten Aufträge nennen
//   qs --teil <i>/<n>        nur den i-ten von n Teilen (ab 1); alle Teile zusammen sind die ganze Suite
//
// Wie viele Aufträge zugleich laufen, begrenzen Kerne und freier Speicher; siehe `qs_auftrag_passt`.

#include <stdlib.h>
#include <string.h>

#define QS_AUSGABE_GRÖSSE (1024 * 1024)
#define QS_ERGEBNIS_MARKE "@qs-ergebnis "
#define QS_MAX_ARBEITER 32
#define QS_ZEITEN_ANZAHL 15

// Belegter Speicher in der Spitze je Prozess, gemessen 2026-12-24 unter Windows (zugesagt ist ein Achtel mehr):
// Wieland-Programme 2,7 GiB, Routinenwerte 1,4 GiB, sonst bis 0,7 GiB
#define QS_SPEICHER_GROẞ_MIB 2800
#define QS_SPEICHER_MITTEL_MIB 1500
#define QS_SPEICHER_NORMAL_MIB 700

typedef struct QS_auftrag_t QS_auftrag_t;
struct QS_auftrag_t
{
    int abschnitt;
    int nummer; // -1: alle gewählten Prüfungen des Abschnitts
    const char* name;
    const char* nur_text;
    int erwartet; // Anzahl der Prüfungen
    int anspruch;
    g64 speicher_mib;

    w32 begonnen;
    w32 fertig;
    int bestanden;
    double dauer_ms;
    char* ausgabe; // bis zum Ausgeben
};

typedef struct QS_verteiler_t QS_verteiler_t;
struct QS_verteiler_t
{
    BIS_betriebssystem_t bs;
    const char* programm;
    QS_auftrag_t* aufträge;
    int anzahl;
    int kapazität;
    int aktueller_abschnitt; // beim Auflisten
    const char* aktueller_text;

    BIS_sperre_t sperre;
    BIS_bedingung_t geändert;
    g64 speicher_frei_mib;
    w32 bildschirm_belegt;
    int laufend;
};

static int
qs_abschnitte_anzahl(void)
{
    return (int)(sizeof(qs_abschnitte) / sizeof(qs_abschnitte[0]));
}

static void
qs_abschnitt_ausführen(int abschnitt, int* ausgeführt, int* bestanden)
{
    QS_abschnitt_kontext_t k = { .bs = bis_bs(), .speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0) };
    k.schöpfer = spf_schöpfer(&k.speicher, &k.speicher, k.bs);
    qs_auswahl.nummer = 0;
    qs_abschnitte[abschnitt].Ausführen(&k);
    *ausgeführt += k.ausgeführt;
    *bestanden += k.bestanden;
    bis_speicher_arena_zerstören(&k.speicher);
}

static g64
qs_freier_speicher_mib(void)
{
#if defined(_WIN32) || defined(WIN32)
    MEMORYSTATUSEX status = { .dwLength = sizeof(status) };
    if (!GlobalMemoryStatusEx(&status))
    {
        return 0;
    }
    // Windows sagt Speicher fest zu, auch unbenutzten: das begrenzt zusätzlich
    n64 zusagbar = status.ullAvailPageFile / 6 * 5;
    n64 frei = status.ullAvailPhys < zusagbar ? status.ullAvailPhys : zusagbar;
    return (g64)(frei >> 20);
#else
    g64 erg = 0;
    char zeile[256];
    FILE* datei = fopen("/proc/meminfo", "r");
    while (datei != NULL && fgets(zeile, sizeof(zeile), datei) != NULL)
    {
        long long kib = 0;
        if (sscanf(zeile, "MemAvailable: %lld kB", &kib) == 1)
        {
            erg = (g64)(kib >> 10);
        }
    }
    if (datei != NULL)
    {
        fclose(datei);
    }
    // In einem Container gilt dessen Grenze (cgroup v2)
    long long grenze = 0;
    datei = fopen("/sys/fs/cgroup/memory.max", "r");
    if (datei != NULL)
    {
        if (fscanf(datei, "%lld", &grenze) == 1 && (erg == 0 || (g64)(grenze >> 20) < erg))
        {
            erg = (g64)(grenze >> 20);
        }
        fclose(datei);
    }
    return erg;
#endif
}

static QS_auftrag_t*
qs_auftrag_hinzufügen(QS_verteiler_t* v)
{
    if (v->anzahl == v->kapazität)
    {
        v->kapazität = v->kapazität > 0 ? v->kapazität * 2 : 64;
        v->aufträge = (QS_auftrag_t*)realloc(v->aufträge, (size_t)v->kapazität * sizeof(QS_auftrag_t));
        if (v->aufträge == NULL)
        {
            fprintf(stderr, "Kein Speicher für die Aufträge\n");
            exit(1);
        }
    }
    QS_auftrag_t* erg = &v->aufträge[v->anzahl++];
    memset(erg, 0, sizeof(*erg));
    return erg;
}

static void
qs_prüfung_auflisten(void* kontext, const char* name, int nummer, int anspruch)
{
    QS_verteiler_t* v = (QS_verteiler_t*)kontext;
    w32 einzeln = qs_abschnitte[v->aktueller_abschnitt].einzeln;
    if (!einzeln && v->anzahl > 0 && v->aufträge[v->anzahl - 1].abschnitt == v->aktueller_abschnitt)
    {
        v->aufträge[v->anzahl - 1].erwartet += 1;
        return;
    }
    QS_auftrag_t* a = qs_auftrag_hinzufügen(v);
    a->abschnitt = v->aktueller_abschnitt;
    a->nummer = einzeln ? nummer : -1;
    a->name = einzeln ? name : qs_abschnitte[v->aktueller_abschnitt].titel;
    a->nur_text = einzeln ? NULL : v->aktueller_text;
    a->erwartet = 1;
    a->anspruch = anspruch | qs_abschnitte[v->aktueller_abschnitt].anspruch;
    a->speicher_mib = ((a->anspruch & QS_ANSPRUCH_GROẞ) != 0 ? QS_SPEICHER_GROẞ_MIB : 0) +
        ((a->anspruch & QS_ANSPRUCH_MITTEL) != 0 ? QS_SPEICHER_MITTEL_MIB : 0);
    a->speicher_mib = a->speicher_mib > 0 ? a->speicher_mib : QS_SPEICHER_NORMAL_MIB;
#if defined(BIS_HAT_ASAN)
    a->speicher_mib += a->speicher_mib / 4;
#endif
}

// Was schon läuft, hat seinen Anteil vom Speicher; allein darf jeder Auftrag laufen. Die Kerne begrenzt die Zahl
// der Arbeiter: ein Stdlib-Programm hat zwar drei Fäden, belegt im Mittel aber nur 1,4 Kerne
static w32
qs_auftrag_passt(const QS_verteiler_t* v, const QS_auftrag_t* a)
{
    if ((a->anspruch & QS_ANSPRUCH_BILDSCHIRM) != 0 && v->bildschirm_belegt)
    {
        return false;
    }
    return v->laufend == 0 || a->speicher_mib <= v->speicher_frei_mib;
}

// Fensterprogramme bilden eine Kette und beginnen zuerst. Dann die großen: der Speicher ist der Engpass, der
// Rest füllt die Lücken
#define QS_RÄNGE 4
static int
qs_auftrag_rang(const QS_auftrag_t* a)
{
    if ((a->anspruch & QS_ANSPRUCH_BILDSCHIRM) != 0) return 0;
    if ((a->anspruch & QS_ANSPRUCH_GROẞ) != 0) return 1;
    if (a->nummer < 0) return 2;
    return 3;
}

static QS_auftrag_t*
qs_auftrag_wählen(QS_verteiler_t* v, w32* offen)
{
    QS_auftrag_t* erg = NULL;
    *offen = false;
    for (int i = 0; i < v->anzahl; ++i)
    {
        QS_auftrag_t* a = &v->aufträge[i];
        if (a->begonnen)
        {
            continue;
        }
        *offen = true;
        if (qs_auftrag_passt(v, a) && (erg == NULL || qs_auftrag_rang(a) < qs_auftrag_rang(erg)))
        {
            erg = a;
        }
    }
    return erg;
}

static int
qs_vorkommen(const char* text, const char* teil)
{
    int erg = 0;
    for (const char* z = strstr(text, teil); z != NULL; z = strstr(z + strlen(teil), teil))
    {
        erg += 1;
    }
    return erg;
}

static void
qs_auftrag_ausführen(QS_verteiler_t* v, QS_auftrag_t* a)
{
    char* ausgabe = (char*)calloc(1, QS_AUSGABE_GRÖSSE);
    if (ausgabe == NULL)
    {
        return;
    }

    char abschnitt[16];
    char nummer[16];
    snprintf(abschnitt, sizeof(abschnitt), "%d", a->abschnitt);
    snprintf(nummer, sizeof(nummer), "%d", a->nummer);
    const char* argumente[] = { v->programm, "--auftrag", abschnitt, nummer, a->nur_text };
    g32 code = -1;
    g64 länge = 0;
    n64 anfang = bis_bs_zeit_ns(&v->bs);
    // Platz für die Meldung unten
    w32 gestartet = bis_bs_prozess_ausführen(&v->bs, argumente, a->nur_text != NULL ? 5 : 4,
        &code, ausgabe, QS_AUSGABE_GRÖSSE - 256, &länge);
    a->dauer_ms = bis_bs_zeit_differenz_ms(anfang, bis_bs_zeit_ns(&v->bs));

    int ausgeführt = 0;
    int bestanden = 0;
    char* marke = strstr(ausgabe, QS_ERGEBNIS_MARKE);
    if (gestartet && marke != NULL &&
        sscanf(marke + strlen(QS_ERGEBNIS_MARKE), "%d/%d", &bestanden, &ausgeführt) == 2 && ausgeführt == a->erwartet)
    {
        a->bestanden = bestanden;
        *marke = '\0';
    }
    else
    {
        // Abgestürzt: es zählt, was bis dahin gemeldet ist
        a->bestanden = qs_vorkommen(ausgabe, ANSI_GRÜN "ERFOLG");
        if (a->bestanden >= a->erwartet)
        {
            a->bestanden = a->erwartet - 1;
        }
        size_t ende = strlen(ausgabe);
        snprintf(ausgabe + ende, 256, "\n%sABSTURZ%s (Exit-Code %d, 0x%08X): der Prozess endete vor seinem Ergebnis\n",
            ANSI_ROT, ANSI_RESET, code, (unsigned)code);
    }
    a->ausgabe = ausgabe;
}

static void
qs_arbeiter(void* kontext)
{
    QS_verteiler_t* v = (QS_verteiler_t*)kontext;
    bis_bs_sperre_sperren(&v->sperre);
    for (;;)
    {
        w32 offen = false;
        QS_auftrag_t* a = qs_auftrag_wählen(v, &offen);
        if (!offen)
        {
            break;
        }
        if (a == NULL)
        {
            bis_bs_bedingung_warten(&v->geändert, &v->sperre);
            continue;
        }

        w32 bildschirm = (a->anspruch & QS_ANSPRUCH_BILDSCHIRM) != 0;
        a->begonnen = true;
        v->laufend += 1;
        v->speicher_frei_mib -= a->speicher_mib;
        v->bildschirm_belegt = v->bildschirm_belegt || bildschirm;
        bis_bs_sperre_entsperren(&v->sperre);

        qs_auftrag_ausführen(v, a);

        bis_bs_sperre_sperren(&v->sperre);
        a->fertig = true;
        v->laufend -= 1;
        v->speicher_frei_mib += a->speicher_mib;
        if (bildschirm)
        {
            v->bildschirm_belegt = false;
        }
        bis_bs_bedingung_wecken_alle(&v->geändert);
    }
    bis_bs_sperre_entsperren(&v->sperre);
}

static int
qs_auftrag_dauer_vergleichen(const void* a, const void* b)
{
    double x = ((const QS_auftrag_t*)a)->dauer_ms;
    double y = ((const QS_auftrag_t*)b)->dauer_ms;
    return x < y ? 1 : x > y ? -1 : 0;
}

static int
qs_gesamtergebnis(BIS_betriebssystem_t* bs, n64 anfang, int bestanden, int ausgeführt)
{
    fprintf(stdout, "\n========================================\n");
    fprintf(stdout, "Gesamtergebnis: %d/%d Prüfungen bestanden (%.2f ms)\n",
        bestanden, ausgeführt, bis_bs_zeit_differenz_ms(anfang, bis_bs_zeit_ns(bs)));
    fprintf(stdout, "========================================\n");
    return bestanden == ausgeführt ? 0 : 1;
}

static int
qs_aufträge_verteilen(QS_verteiler_t* v, int gleichzeitig, w32 mit_zeiten)
{
    n64 anfang = bis_bs_zeit_ns(&v->bs);
    int kerne = (int)bis_bs_cpu_kerne();
    // Ein Fünftel bleibt für alles andere auf dem Rechner
    v->speicher_frei_mib = qs_freier_speicher_mib() * 4 / 5;
    int arbeiter = gleichzeitig > 0 ? gleichzeitig : kerne;
    arbeiter = arbeiter > QS_MAX_ARBEITER ? QS_MAX_ARBEITER : arbeiter;
    arbeiter = arbeiter > v->anzahl ? v->anzahl : arbeiter;
    arbeiter = arbeiter < 1 ? 1 : arbeiter;
    fprintf(stdout, "%d Aufträge, höchstens %d zugleich, %d Kerne, %lld MiB Speicher\n",
        v->anzahl, arbeiter, kerne, (long long)v->speicher_frei_mib);
    fflush(stdout);

    bis_bs_sperre_init(&v->sperre);
    bis_bs_bedingung_init(&v->geändert);
    BIS_faden_t fäden[QS_MAX_ARBEITER] = {0};
    int gestartet = 0;
    while (gestartet < arbeiter && bis_bs_faden_starten(&fäden[gestartet], qs_arbeiter, v))
    {
        gestartet += 1;
    }
    if (gestartet == 0)
    {
        qs_arbeiter(v);
    }

    // In fester Reihenfolge ausgeben, sobald alles davor fertig ist
    int bestanden = 0;
    int erwartet = 0;
    for (int i = 0; i < v->anzahl; ++i)
    {
        QS_auftrag_t* a = &v->aufträge[i];
        bis_bs_sperre_sperren(&v->sperre);
        while (!a->fertig)
        {
            bis_bs_bedingung_warten(&v->geändert, &v->sperre);
        }
        bis_bs_sperre_entsperren(&v->sperre);

        if (i == 0 || v->aufträge[i - 1].abschnitt != a->abschnitt)
        {
            fprintf(stdout, "\n--- %s ---\n", qs_abschnitte[a->abschnitt].titel);
        }
        fputs(a->ausgabe != NULL ? a->ausgabe : "Kein Speicher für die Ausgabe\n", stdout);
        fflush(stdout);
        free(a->ausgabe);
        a->ausgabe = NULL;
        bestanden += a->bestanden;
        erwartet += a->erwartet;
    }
    for (int i = 0; i < gestartet; ++i)
    {
        bis_bs_faden_warten(&fäden[i]);
    }
    bis_bs_bedingung_zerstören(&v->geändert);
    bis_bs_sperre_zerstören(&v->sperre);

    int erg = qs_gesamtergebnis(&v->bs, anfang, bestanden, erwartet);
    if (mit_zeiten)
    {
        qsort(v->aufträge, (size_t)v->anzahl, sizeof(QS_auftrag_t), qs_auftrag_dauer_vergleichen);
        for (int i = 0; i < v->anzahl && i < QS_ZEITEN_ANZAHL; ++i)
        {
            fprintf(stdout, "%8.1f s  %s\n", v->aufträge[i].dauer_ms / 1000.0, v->aufträge[i].name);
        }
    }
    return erg;
}

// Teilt die Aufträge reihum auf, je Rang für sich: so bekommt jeder Teil gleich viele große
static void
qs_teil_behalten(QS_verteiler_t* v, int teil, int teile)
{
    int je_rang[QS_RÄNGE] = {0};
    int anzahl = 0;
    for (int i = 0; i < v->anzahl; ++i)
    {
        if (je_rang[qs_auftrag_rang(&v->aufträge[i])]++ % teile == teil - 1)
        {
            v->aufträge[anzahl++] = v->aufträge[i];
        }
    }
    fprintf(stdout, "Teil %d von %d: %d von %d Aufträgen\n", teil, teile, anzahl, v->anzahl);
    v->anzahl = anzahl;
}

static int
qs_nutzung(void)
{
    fprintf(stderr, "Nutzung: qs [--nur <Text>]... [--teil <i>/<n>] [--gleichzeitig <N>] [--nacheinander] [--zeiten]\n");
    return 2;
}

static int
qs_verteiler_starten(int argc, char** argv)
{
    bis_bs_argumente_utf8(&argc, &argv);
    QS_verteiler_t v = { .bs = bis_bs(), .programm = argv[0] };
    bis_bs_konsole_init(&v.bs);

    if (argc >= 4 && strcmp(argv[1], "--auftrag") == 0)
    {
        int abschnitt = atoi(argv[2]);
        if (abschnitt < 0 || abschnitt >= qs_abschnitte_anzahl())
        {
            return qs_nutzung();
        }
        int ausgeführt = 0;
        int bestanden = 0;
        qs_auswahl.nur_nummer = atoi(argv[3]);
        qs_auswahl.nur_text = argc >= 5 ? argv[4] : NULL;
        qs_abschnitt_ausführen(abschnitt, &ausgeführt, &bestanden);
        fflush(stderr);
        fprintf(stdout, QS_ERGEBNIS_MARKE "%d/%d\n", bestanden, ausgeführt);
        return bestanden == ausgeführt ? 0 : 1;
    }

    char nur_texte[1024] = {0};
    const char* nur = NULL;
    int gleichzeitig = 0;
    int teil = 1;
    int teile = 1;
    w32 nacheinander = false;
    w32 mit_zeiten = false;
    for (int i = 1; i < argc; ++i)
    {
        if (strcmp(argv[i], "--nur") == 0 && i + 1 < argc && argv[i + 1][0] != '\0')
        {
            size_t länge = strlen(nur_texte);
            if (länge + strlen(argv[i + 1]) + 2 > sizeof(nur_texte))
            {
                return qs_nutzung();
            }
            if (nur != NULL)
            {
                nur_texte[länge++] = QS_TEXT_TRENNER;
            }
            strcpy(nur_texte + länge, argv[++i]);
            nur = nur_texte;
        }
        else if (strcmp(argv[i], "--gleichzeitig") == 0 && i + 1 < argc && atoi(argv[i + 1]) > 0)
        {
            gleichzeitig = atoi(argv[++i]);
        }
        else if (strcmp(argv[i], "--teil") == 0 && i + 1 < argc && sscanf(argv[i + 1], "%d/%d", &teil, &teile) == 2 &&
            teil >= 1 && teil <= teile)
        {
            ++i;
        }
        else if (strcmp(argv[i], "--nacheinander") == 0)
        {
            nacheinander = true;
        }
        else if (strcmp(argv[i], "--zeiten") == 0)
        {
            mit_zeiten = true;
        }
        else
        {
            return qs_nutzung();
        }
    }

    // Erst auflisten: so steht auch bei einem Absturz fest, wie viele Prüfungen fehlen
    qs_auswahl.Auflisten = qs_prüfung_auflisten;
    qs_auswahl.kontext = &v;
    for (int i = 0; i < qs_abschnitte_anzahl(); ++i)
    {
        int keine = 0;
        v.aktueller_abschnitt = i;
        v.aktueller_text = qs_enthält_einen(qs_abschnitte[i].titel, nur) ? NULL : nur;
        qs_auswahl.nur_text = v.aktueller_text;
        qs_abschnitt_ausführen(i, &keine, &keine);
    }
    qs_auswahl = (QS_auswahl_t){ .nur_nummer = -1 };
    if (v.anzahl == 0)
    {
        fprintf(stderr, "Keine Prüfung enthält »%s«\n", nur != NULL ? nur : "");
        return 2;
    }
    if (teile > 1)
    {
        qs_teil_behalten(&v, teil, teile);
    }

    int erg = 0;
    if (nacheinander)
    {
        n64 anfang = bis_bs_zeit_ns(&v.bs);
        int ausgeführt = 0;
        int bestanden = 0;
        for (int i = 0; i < v.anzahl; ++i)
        {
            QS_auftrag_t* a = &v.aufträge[i];
            if (i == 0 || a[-1].abschnitt != a->abschnitt)
            {
                fprintf(stdout, "\n--- %s ---\n", qs_abschnitte[a->abschnitt].titel);
            }
            qs_auswahl.nur_nummer = a->nummer;
            qs_auswahl.nur_text = a->nur_text;
            qs_abschnitt_ausführen(a->abschnitt, &ausgeführt, &bestanden);
        }
        erg = qs_gesamtergebnis(&v.bs, anfang, bestanden, ausgeführt);
    }
    else
    {
        erg = qs_aufträge_verteilen(&v, gleichzeitig, mit_zeiten);
    }
    free(v.aufträge);
    return erg;
}
