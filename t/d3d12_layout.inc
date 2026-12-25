// std/grafik/d3d12_system.sss und std/schreibtisch_system.sss gegen die Kopfdateien des Windows-SDK: Größen der
// Strukturen, Plätze der benutzten COM-Methoden und die Kennungen der Schnittstellen. `## C: Name` nennt den Namen dort,
// `## C++: Name` nimmt die folgenden Tabellen aus.

// Die Helfer braucht nur Windows: anderswo gibt es die Kopfdateien nicht
#if defined(_WIN32) || defined(WIN32)

#define QS_DX_PLATZ 32768

typedef struct QS_dx_t
{
    char c[QS_DX_PLATZ];       // C-Programm
    char sss[QS_DX_PLATZ];     // SSS-Programm
    char plätze[QS_DX_PLATZ];  // aus der Datei gelesene Plätze, in der Reihenfolge der C-Ausgabe
    char erwartet_plätze[QS_DX_PLATZ];
} QS_dx_t;

static void
qs_dx_dazu(char* ziel, const char* format, ...)
{
    size_t länge = strlen(ziel);
    va_list a;
    va_start(a, format);
    vsnprintf(ziel + länge, QS_DX_PLATZ - länge, format, a);
    va_end(a);
}

static w32
qs_dx_wort(const char** z, char* wort, size_t platz)
{
    size_t n = 0;
    const unsigned char* p = (const unsigned char*)*z;
    while (*p == ' ') ++p;
    while (*p != '\0' && *p != ' ' && *p != '\n' && *p != '\r' && *p != '|' && n + 1 < platz)
    {
        wort[n++] = (char)*p++;
    }
    wort[n] = '\0';
    *z = (const char*)p;
    return n > 0;
}

// Der Anfang beider Programme
static void
qs_dx_beginnen(QS_dx_t* dx)
{
    qs_dx_dazu(dx->c,
        "#define CINTERFACE\n#define COBJMACROS\n#define INITGUID\n#include <windows.h>\n#include <initguid.h>\n"
        "#include <shobjidl.h>\n#include <d3d12.h>\n#include <d3d12sdklayers.h>\n#include <dxgi1_4.h>\n#include <stddef.h>\n#include <stdio.h>\n"
        "static void g(const GUID* i) { printf(\"%%lu\\n%%u\\n%%u\\n\", (unsigned long)i->Data1, i->Data2, i->Data3);\n"
        "  for (int k = 0; k < 8; ++k) printf(\"%%u\\n\", i->Data4[k]); }\n"
        "int main(void) {\n");
    qs_dx_dazu(dx->sss, "#import \"std/schreibtisch.sss\".\n#lade \"std/grafik/d3d12_system.sss\"\nAusführen || () -> G32\n{\n");
}

// Liest eine Datei und ergänzt beide Programme; liefert die Zahl der geprüften Stellen
static g32
qs_dx_lesen(BIS_speicher_t* sp, QS_dx_t* dx, BIS_text_t datei)
{
    char* text = sp->Anfordern(sp, (g64)datei.größe + 1);
    memcpy(text, datei.daten, (size_t)datei.größe);
    text[datei.größe] = '\0';

    g32 anzahl = 0;
    char c_name[96] = "";   // aus dem letzten `## C: …`
    char tabelle[96] = "";  // Schnittstelle der nächsten `…Tabelle`, leer: nicht prüfen
    g32 platz = -1;         // >= 0: innerhalb einer Tabelle
    for (char* zeile = strtok(text, "\n"); zeile != NULL; zeile = strtok(NULL, "\n"))
    {
        const char* marke = strstr(zeile, "## C: ");
        if (marke != NULL)
        {
            const char* z = marke + 6;
            qs_dx_wort(&z, c_name, sizeof(c_name));
        }
        if (strstr(zeile, "## C++: ") != NULL)
        {
            c_name[0] = '\0';
            tabelle[0] = '\0';
        }
        const char* z = zeile;
        char name[128];
        if (platz >= 0)
        {
            if (strchr(zeile, '}') != NULL && strstr(zeile, "fremd") == NULL)
            {
                platz = -1;
                continue;
            }
            if (!qs_dx_wort(&z, name, sizeof(name)) || name[0] == '{')
            {
                continue;
            }
            const char* lücke = strstr(zeile, "| [");
            if (strncmp(name, "lücke", strlen("lücke")) == 0 && lücke != NULL)
            {
                platz += atoi(lücke + 3);
                continue;
            }
            if (tabelle[0] == '\0')
            {
                continue;
            }
            qs_dx_dazu(dx->plätze, "  printf(\"%%u\\n\", (unsigned)(offsetof(%sVtbl, %s) / sizeof(void*)));\n", tabelle, name);
            qs_dx_dazu(dx->erwartet_plätze, "%d\n", platz);
            platz += 1;
            anzahl += 1;
            continue;
        }
        if (strstr(zeile, "|| schablone") == NULL || !qs_dx_wort(&z, name, sizeof(name)))
        {
            continue;
        }
        size_t n = strlen(name);
        if (n > 7 && strcmp(name + n - 7, "Tabelle") == 0)
        {
            platz = 0;
            continue;
        }
        if (c_name[0] == '\0')
        {
            continue;
        }
        if (strstr(zeile, "tabelle | *") != NULL)
        {
            snprintf(tabelle, sizeof(tabelle), "%s", c_name); // eine Schnittstelle
        }
        else
        {
            qs_dx_dazu(dx->c, "  printf(\"%%u\\n\", (unsigned)sizeof(%s));\n", c_name);
            qs_dx_dazu(dx->sss, "    #ausgabe TypGröße(%s)\n", name);
            anzahl += 1;
        }
        c_name[0] = '\0';
    }
    return anzahl;
}

// Die Kennungen und das Ende beider Programme
static void
qs_dx_beenden(QS_dx_t* dx)
{
    static const char* const kennungen[][2] = {
        {"Debug", "ID3D12Debug"}, {"Gerät", "ID3D12Device"}, {"Meldungen", "ID3D12InfoQueue"},
        {"Schlange", "ID3D12CommandQueue"}, {"Vergeber", "ID3D12CommandAllocator"},
        {"Liste", "ID3D12GraphicsCommandList"}, {"Zaun", "ID3D12Fence"}, {"Ressource", "ID3D12Resource"},
        {"Haufen", "ID3D12DescriptorHeap"}, {"Wurzel", "ID3D12RootSignature"}, {"Leitung", "ID3D12PipelineState"},
        {"Fabrik", "IDXGIFactory4"}, {"Adapter", "IDXGIAdapter"},
    };
    for (size_t i = 0; i < sizeof(kennungen) / sizeof(kennungen[0]); ++i)
    {
        qs_dx_dazu(dx->c, "  g(&IID_%s);\n", kennungen[i][1]);
        qs_dx_dazu(dx->sss,
            "    k%zu | DxGuid = DxKennung%s().\n    #ausgabe k%zu/a\n    #ausgabe k%zu/b\n    #ausgabe k%zu/c\n"
            "    für i%zu | 0..8 { #ausgabe k%zu/d[i%zu] }\n", i, kennungen[i][0], i, i, i, i, i, i);
    }
    qs_dx_dazu(dx->c, "%s  return 0;\n}\n", dx->plätze);
    qs_dx_dazu(dx->sss, "    ergo 0.\n}\n");
}

// Nur die Zeilen mit Zahlen, mit »\n« getrennt
static void
qs_dx_zahlen(const char* roh, char* ziel)
{
    ziel[0] = '\0';
    for (const char* z = roh; *z != '\0';)
    {
        const char* ende = strchr(z, '\n');
        size_t n = ende != NULL ? (size_t)(ende - z) : strlen(z);
        while (n > 0 && (z[n - 1] == '\r' || z[n - 1] == ' ')) --n;
        w32 zahl = n > 0;
        for (size_t i = 0; i < n; ++i) zahl = zahl && z[i] >= '0' && z[i] <= '9';
        if (zahl) qs_dx_dazu(ziel, "%.*s\n", (int)n, z);
        z = ende != NULL ? ende + 1 : z + strlen(z);
    }
}

#endif

Prüfung_Ergebnis
stdlib_prüfer_d3d12_layout_prüfen(SPF_schöpfer_t* schöpfer, Stdlib_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
#if defined(_WIN32) || defined(WIN32)
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    BIS_text_t datei = qs_stdlib_datei_lesen(&sp, "d/std/grafik/d3d12_system.sss");
    TEST_ANNAHME(datei.größe > 0, "d3d12_system.sss fehlt");
    BIS_text_t dialoge = qs_stdlib_datei_lesen(&sp, "d/std/schreibtisch_system.sss");
    TEST_ANNAHME(dialoge.größe > 0, "schreibtisch_system.sss fehlt");

    QS_dx_t* dx = sp.Anfordern(&sp, (g64)sizeof(QS_dx_t));
    memset(dx, 0, sizeof(QS_dx_t));
    qs_dx_beginnen(dx);
    TEST_ANNAHME(qs_dx_lesen(&sp, dx, datei) > 50, "Zu wenige Stellen gefunden: die Datei wurde nicht verstanden");
    TEST_ANNAHME(qs_dx_lesen(&sp, dx, dialoge) > 15, "Zu wenige Stellen in schreibtisch_system.sss");
    qs_dx_beenden(dx);

    BIS_text_t c = {.daten = dx->c, .größe = (g32)strlen(dx->c)};
    BIS_text_t sss = {.daten = dx->sss, .größe = (g32)strlen(dx->sss)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_dx.c"), c), "C-Programm schreiben");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_dx.sss"), sss), "SSS-Programm schreiben");

    char* c_aus = sp.Anfordern(&sp, QS_DX_PLATZ);
    char* sss_aus = sp.Anfordern(&sp, QS_DX_PLATZ);
    g32 code = -1;
    const char* bauen[] = {"clang", "-std=c17", "e/qs_dx.c", "-o", "e/qs_dx.exe"};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, bauen, 5, &code, c_aus, QS_DX_PLATZ, NULL), "clang ausführen");
    if (code != 0)
    {
        fprintf(stderr, "%s\n", c_aus);
    }
    TEST_ANNAHME(code == 0, "Das C-Programm gegen d3d12.h übersetzt nicht");
    const char* c_lauf[] = {"e/qs_dx.exe"};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, c_lauf, 1, &code, c_aus, QS_DX_PLATZ, NULL) && code == 0, "C-Programm");
    const char* sss_lauf[] = {"e/sss.exe", "e/qs_dx.sss"};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, sss_lauf, 2, &code, sss_aus, QS_DX_PLATZ, NULL), "sss ausführen");
    if (code != 0)
    {
        fprintf(stderr, "%s\n", sss_aus);
    }
    TEST_ANNAHME(code == 0, "SSS-Programm");

    char* c_zahlen = sp.Anfordern(&sp, QS_DX_PLATZ);
    char* sss_zahlen = sp.Anfordern(&sp, QS_DX_PLATZ);
    qs_dx_zahlen(c_aus, c_zahlen);
    qs_dx_zahlen(sss_aus, sss_zahlen);
    qs_dx_dazu(sss_zahlen, "%s", dx->erwartet_plätze);
    if (strcmp(c_zahlen, sss_zahlen) != 0)
    {
        // Erste abweichende Zeile samt Umgebung des C-Programms
        g32 zeile = 1;
        size_t i = 0;
        while (c_zahlen[i] != '\0' && c_zahlen[i] == sss_zahlen[i])
        {
            zeile += c_zahlen[i] == '\n';
            ++i;
        }
        fprintf(stderr, "\n  Abweichung in Zahl %d (e/qs_dx.c zeigt, was dort steht)\n", (int)zeile);
    }
    TEST_ANNAHME(strcmp(c_zahlen, sss_zahlen) == 0, "Die Schnittstellen weichen vom Windows-SDK ab");

    bis_bs_datei_löschen(&bs, bis_text("e/qs_dx.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_dx.sss"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_dx.exe"));
    bis_speicher_arena_zerstören(&sp);
#endif
    return prüfung_ergebnis_erfolg();
}
