// Prüfungen der Fremdschnittstelle (k/ffi.md, Stufe 1)
#include "fremd_prüfungen.h"

#include "spf/version.h"

#include <stdio.h>
#include <string.h>

// Ohne Header, damit das Übersetzen keine Systemumgebung braucht
static const char qs_fremd_c_quelle[] =
    "#ifdef _WIN32\n#define E __declspec(dllexport)\n#else\n#define E\n#endif\n"
    "typedef signed char i8; typedef unsigned char u8; typedef short i16; typedef unsigned short u16;\n"
    "typedef int i32; typedef unsigned u32; typedef long long i64; typedef unsigned long long u64;\n"
    "E i64 qs_viele(i8 a, u8 b, i16 c, u16 d, i32 e, u32 f, i64 g, u64 h, i8 i, i16 j) {\n"
    "  return a + 3*(i64)b + 5*(i64)c + 7*(i64)d + 11*(i64)e + 13*(i64)f + 17*g + 19*(i64)h + 23*(i64)i + 29*(i64)j; }\n"
    "E double qs_gleit(float a, double b, float c, double d, float e, double f, float g, double h, float i, float j) {\n"
    "  return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j; }\n"
    "E double qs_gemischt(i32 a, double b, i32 c, float d, i32 e, double f, i32 g, float h, i32 i) {\n"
    "  return a + 10*b + 100*c + 1000*d + 10000*e + 100000*f + 1000000*g + 10000000*h + 100000000.0*i; }\n"
    "E i8 qs_i8(void) { return -1; }\n"
    "E u8 qs_u8(void) { return 255; }\n"
    "E i16 qs_i16(void) { return -2; }\n"
    "E u16 qs_u16(void) { return 65535; }\n"
    "E i32 qs_i32(void) { return -3; }\n"
    "E u32 qs_u32(void) { return 4294967295u; }\n"
    "E float qs_f32(float x) { return x / 4; }\n"
    "struct satz { i8 a; i32 b; i16 c; i64 d; float e; u8 f[5]; double g; };\n"
    "E void qs_satz_füllen(struct satz* s) {\n"
    "  s->a = -4; s->b = 100000; s->c = -300; s->d = 1234567890123; s->e = 1.5f;\n"
    "  for (int i = 0; i < 5; ++i) s->f[i] = (u8)(10 + i); s->g = 2.25; }\n"
    "E i32 qs_satz_größe(void) { return (i32)sizeof(struct satz); }\n"
    "struct kennung { i32 wert; };\n"
    "static struct kennung qs_die_kennung;\n"
    "E i32 qs_öffnen(struct kennung** aus, i32 wert) {\n"
    "  if (wert < 0) { *aus = 0; return 1; } qs_die_kennung.wert = wert; *aus = &qs_die_kennung; return 0; }\n"
    "E i32 qs_lesen(struct kennung* g) { return g->wert; }\n"
    "struct knoten { i32 wert; const struct knoten* nächster; };\n"
    "E i32 qs_summe(const struct knoten* k) { i32 s = 0; for (; k; k = k->nächster) s += k->wert; return s; }\n"
    "E i32 qs_farbe(i32 f) { return f * 2; }\n"
    "static i32 qs_zähler;\n"
    "E void qs_zählen(void) { ++qs_zähler; }\n"
    "E i32 qs_stand(void) { return qs_zähler; }\n"
    "E i32* qs_null(void) { return 0; }\n"
    "struct paar { const i32* p; const i32* q[2]; };\n"
    "static const i32 qs_sieben = 7;\n"
    "E void qs_paar_leeren(struct paar* s) { s->p = 0; s->q[0] = &qs_sieben; s->q[1] = 0; }\n"
    "E struct paar qs_paar(void) { struct paar s; qs_paar_leeren(&s); return s; }\n"
    "E const i32* qs_vielleicht(i32 x) { static i32 w; w = x; return x ? &w : 0; }\n"
    "E i32 qs_va_ganz(i32 n, ...) { __builtin_va_list a; __builtin_va_start(a, n); i32 s = 0;\n"
    "  for (i32 i = 0; i < n; ++i) s += __builtin_va_arg(a, i32); __builtin_va_end(a); return s; }\n"
    "E i64 qs_va_lang(i32 n, ...) { __builtin_va_list a; __builtin_va_start(a, n); i64 s = 0;\n"
    "  for (i32 i = 0; i < n; ++i) s += __builtin_va_arg(a, i64); __builtin_va_end(a); return s; }\n"
    "E double qs_va_gleit(i32 n, ...) { __builtin_va_list a; __builtin_va_start(a, n); double s = 0;\n"
    "  for (i32 i = 0; i < n; ++i) s += __builtin_va_arg(a, double); __builtin_va_end(a); return s; }\n"
    "E double qs_va_gemischt(i32 n, ...) { __builtin_va_list a; __builtin_va_start(a, n); double s = 0;\n"
    "  for (i32 i = 0; i < n; ++i) { s += __builtin_va_arg(a, i32); s += 10 * __builtin_va_arg(a, double); }\n"
    "  __builtin_va_end(a); return s; }\n"
    "E double qs_va_promo(i32 n, ...) { __builtin_va_list a; __builtin_va_start(a, n);\n"
    "  i32 x = __builtin_va_arg(a, i32); u32 y = __builtin_va_arg(a, u32); double z = __builtin_va_arg(a, double);\n"
    "  __builtin_va_end(a); return x + y * 100.0 + z * 10000.0; }\n";

#define QS_FREMD_KOPF \
    "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n" \
    "Q || #bibliothek »./qs_fremd_c.obj«.\n" \
    "Kennung || fremd typ.\n" \
    "Satz || schablone { a | G8. b | G32. c | G16. d | G64. e | D32. f | [5]N8. g | D64. }\n" \
    "Knoten || schablone { wert | G32. nächster | Option[*Knoten]. }\n" \
    "Farbe || variante(G32) { Rot = 1. Blau = 21. }\n" \
    "Paar || schablone { p | *G32. q | [2]*G32. }\n" \
    "fremd Q {\n" \
    "  Viele || (a | G8; b | N8; c | G16; d | N16; e | G32; f | N32; g | G64; h | N64; i | G8; j | G16) -> G64 = »qs_viele«.\n" \
    "  Gleit || (a | D32; b | D64; c | D32; d | D64; e | D32; f | D64; g | D32; h | D64; i | D32; j | D32) -> D64 = »qs_gleit«.\n" \
    "  Gemischt || (a | G32; b | D64; c | G32; d | D32; e | G32; f | D64; g | G32; h | D32; i | G32) -> D64 = »qs_gemischt«.\n" \
    "  qs_i8 || () -> G8.  qs_u8 || () -> N8.  qs_i16 || () -> G16.  qs_u16 || () -> N16.\n" \
    "  qs_i32 || () -> G32.  qs_u32 || () -> N32.  qs_f32 || (x | D32) -> D32.\n" \
    "  SatzFüllen || (s | *Satz) = »qs_satz_fuellen«.\n" \
    "  SatzGröße || () -> G32 = »qs_satz_groesse«.\n" \
    "  Öffnen || (aus | *Option[*Kennung]; zahl | G32) -> G32 = »qs_oeffnen«.\n" \
    "  qs_lesen || (g | *Kennung) -> G32.\n" \
    "  qs_summe || (k | *Knoten) -> G32.\n" \
    "  qs_farbe || (f | Farbe) -> G32.\n" \
    "  Zählen || () -> Einheit = »qs_zaehlen«.\n" \
    "  qs_stand || () -> G32.\n" \
    "  Vielleicht || (x | G32) -> Option[*G32] = »qs_vielleicht«.\n" \
    "  qs_null || () -> *G32.\n" \
    "  PaarFüllen || (s | *Paar) = »qs_paar_leeren«.\n" \
    "  qs_paar || () -> Paar.\n" \
    "}\n" \
    "A || fremd »./qs_fremd_c.obj« { qs_i32 || () -> G32.  qs_u8 || () -> N8.  Viertel || (x | D32) -> D32 = »qs_f32«. }\n" \
    "B || fremd »./qs_fremd_c.obj« { qs_i32 || () -> G32.  Doppelt || (f | G32) -> G32 = »qs_farbe«. }\n" \
    "mit B/{Doppelt}.\n"

static const char qs_fremd_programm[] =
    QS_FREMD_KOPF
    "Ausführen || () -> G32\n"
    "{\n"
    "  annahme(Viele(-1; 200; -300; 60000; -5; 4000000000; -7; 8; -9; -10) == 52000418580).\n"
    "  annahme(Gleit(1,0; 2,0; 3,0; 4,0; 5,0; 6,0; 7,0; 8,0; 9,0; 10,0) == 385,0).\n"
    "  annahme(Gemischt(1; 2,0; 3; 4,0; 5; 6,0; 7; 8,0; 9) == 987654321,0).\n"
    "  a | G32 = qs_i8().  annahme(a == -1).\n"
    "  b | G32 = qs_u8().  annahme(b == 255).\n"
    "  c | G32 = qs_i16(). annahme(c == -2).\n"
    "  d | G32 = qs_u16(). annahme(d == 65535).\n"
    "  e | G64 = qs_i32(). annahme(e == -3).\n"
    "  f | N64 = qs_u32(). annahme(f == 4294967295).\n"
    "  annahme(qs_f32(10,0) == 2,5).\n"
    "  s | Satz.\n"
    "  SatzFüllen(&s).\n"
    "  annahme(SatzGröße() == 48).\n"
    "  annahme(s/a == -4 ∧ s/b == 100000 ∧ s/c == -300 ∧ s/d == 1234567890123).\n"
    "  annahme(s/e == 1,5 ∧ s/f[0] == 10 ∧ s/f[4] == 14 ∧ s/g == 2,25).\n"
    "  g | Option[*Kennung].\n"
    "  annahme(Öffnen(&g; 42) == 0).\n"
    "  weiche g { /Etwas(zgr) => { annahme(qs_lesen(zgr) == 42). } /Nichts => { unerreichbar. } }\n"
    "  annahme(Öffnen(&g; -1) == 1).\n"
    "  weiche g { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
    "  z | Knoten = { /wert = 3; /nächster = /Nichts }.\n"
    "  y | Knoten = { /wert = 20; /nächster = /Etwas(&z) }.\n"
    "  x | Knoten = { /wert = 100; /nächster = /Etwas(&y) }.\n"
    "  annahme(qs_summe(&x) == 123).\n"
    "  annahme(qs_farbe(Farbe/Blau) == 42).\n"
    "  Zählen(). Zählen().\n"
    "  annahme(qs_stand() == 2).\n"
    "  weiche Vielleicht(7) { /Etwas(w) => { annahme(*w == 7). } /Nichts => { unerreichbar. } }\n"
    "  weiche Vielleicht(0) { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
    "  annahme(A/qs_i32() == -3 ∧ B/qs_i32() == -3 ∧ qs_i32() == -3).\n"
    "  annahme(A/Viertel(10,0) == 2,5 ∧ Doppelt(21) == 42).\n"
    "  { mit A/{Viertel}. annahme(Viertel(2,0) == 0,5). }\n"
    "  lies |= A/qs_u8.\n"
    "  annahme(lies() == 255).\n"
    "  #ausgabe 4711\n"
    "  ergo 0.\n"
    "}\n";

static const char qs_fremd_variadisch_programm[] =
    "Va || #bibliothek »./qs_fremd_c.obj«.\n"
    "fremd Va {\n"
    "  qs_va_ganz || (n | G32; args | ...) -> G32.\n"
    "  qs_va_lang || (n | G32; args | ...) -> G64.\n"
    "  qs_va_gleit || (n | G32; args | ...) -> D64.\n"
    "  qs_va_gemischt || (n | G32; args | ...) -> D64.\n"
    "  qs_va_promo || (n | G32; args | ...) -> D64.\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  annahme(qs_va_ganz(0) == 0).\n"
    "  annahme(qs_va_ganz(3; 1; 2; 3) == 6).\n"
    "  annahme(qs_va_ganz(10; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10) == 55).\n"
    "  x | G64 = 5.\n"
    "  annahme(qs_va_lang(3; 3000000000; x; -1) == 3000000004).\n"
    "  annahme(qs_va_gleit(4; 1,5; 2,5; 3,5; 4,5) == 12,0).\n"
    "  annahme(qs_va_gemischt(6; 1; 1,5; 2; 2,5; 3; 3,5; 4; 4,5; 5; 5,5; 6; 6,5) == 261,0).\n"
    "  g | G8 = -1.\n"
    "  h | N16 = 7.\n"
    "  d | D32 = 1,5.\n"
    "  annahme(qs_va_promo(3; g; h; d) == 15699,0).\n"
    "  f | [4]G32.\n"
    "  f[0] = 10. f[1] = 20. f[2] = 30. f[3] = 40.\n"
    "  annahme(qs_va_ganz(4; ..f) == 100).\n"
    "  annahme(qs_va_ganz(5; 1000; ..f) == 1100).\n"
    "  #ausgabe 4711\n"
    "  ergo 0.\n"
    "}\n";

// Schablonen als Wert: C-Quelle und Programm aus einer Formtabelle (t/fremd_wert_daten.inc)
#include "fremd_wert_daten.inc"

// Callbacks: C-Bibliothek und Programme (t/fremd_rueckruf_daten.inc)
#include "fremd_rueckruf_daten.inc"

static const char qs_fremd_null_programm[] =
    QS_FREMD_KOPF
    "Ausführen || () -> G32\n"
    "{\n"
    "  z |= qs_null().\n"
    "  ergo *z.\n"
    "}\n";

// Zeigerfelder, die C beschreibt (k/ffi.md 5.4): Erst das Lesen eines `*T`, das null ist, bricht ab
#define QS_FREMD_FELD_NULL(HOLEN, LESEN) \
    QS_FREMD_KOPF \
    "Ausführen || () -> G32\n" \
    "{\n" \
    "  s | Paar = " HOLEN "\n" \
    "  annahme(*s/q[0] == 7).\n" \
    "  ort |= &s/p.\n" \
    "  kopie |= s.\n" \
    "  #ausgabe 4711\n" \
    "  " LESEN "\n" \
    "  ergo 0.\n" \
    "}\n"

typedef struct qs_fremd_feld_null_t
{
    const char* programm;
    const char* feld; // steht in der Meldung; NULL: läuft durch
} qs_fremd_feld_null_t;

static const qs_fremd_feld_null_t qs_fremd_feld_null[] = {
    {QS_FREMD_FELD_NULL("qs_paar().", "ergo *s/p."), "Paar/p"},
    {QS_FREMD_FELD_NULL("qs_paar(). s/p = s/q[0]. s/q[1] = s/p. PaarFüllen(&s).", "z |= &s. ergo *z/p."), "Paar/p"},
    {QS_FREMD_FELD_NULL("qs_paar().", "ergo *s/q[1]."), "Paar/q"},
    {QS_FREMD_FELD_NULL("qs_paar().", "x | G32 = 3. s/p = &x. annahme(*s/p == 3)."), NULL},
};

// Exportierte Funktionen lassen den Binder Importbibliotheken anlegen
static void
qs_fremd_nebendateien_löschen(BIS_betriebssystem_t* bs)
{
    const char* const dateien[] = {"e/qs_fremd.exp", "e/qs_fremd.lib", "e/qs_fremd_vm.exp", "e/qs_fremd_vm.lib", "e/qs_fremd_wvm.exp", "e/qs_fremd_wvm.lib"};
    for (size_t i = 0; i < sizeof(dateien) / sizeof(dateien[0]); ++i)
    {
        bis_bs_datei_löschen(bs, bis_text((char*)dateien[i]));
    }
}

static w32
qs_fremd_c_quelle_schreiben(BIS_betriebssystem_t* bs)
{
    // Umlaute kommen in den C-Namen nicht vor
    char c_quelle[sizeof(qs_fremd_c_quelle)];
    memcpy(c_quelle, qs_fremd_c_quelle, sizeof(qs_fremd_c_quelle));
    static const char* const ersatz[][2] = {
        {"qs_satz_füllen", "qs_satz_fuellen"}, {"qs_satz_größe", "qs_satz_groesse"},
        {"qs_öffnen", "qs_oeffnen"}, {"qs_zähler", "qs_zaehler"}, {"qs_zählen", "qs_zaehlen"},
    };
    for (size_t e = 0; e < sizeof(ersatz) / sizeof(ersatz[0]); ++e)
    {
        char* stelle;
        while ((stelle = strstr(c_quelle, ersatz[e][0])) != NULL)
        {
            size_t alt = strlen(ersatz[e][0]);
            size_t neu = strlen(ersatz[e][1]);
            memmove(stelle + neu, stelle + alt, strlen(stelle + alt) + 1);
            memcpy(stelle, ersatz[e][1], neu);
        }
    }

    BIS_text_t inhalt = {.daten = c_quelle, .größe = (g32)strlen(c_quelle)};
    return bis_bs_datei_schreiben(bs, bis_text("e/qs_fremd_c.c"), inhalt);
}

static void
fremd_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Fremd_Prüfer* prüfer,
    BIS_text_t name,
    Fremd_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Fremd_Prüfer
fremd_prüfer(void)
{
    Fremd_Prüfer erg = {0};
    return erg;
}

void
fremd_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer, FILE* ausgabe)
{
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: C-Bibliothek nativ (ABI, Layout, Kennungen, -O0/-O2)"), fremd_prüfer_nativ_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Schablonen als Wert nativ (1 bis 24 Byte, Ganzzahl/float/double/gemischt, -O0/-O2)"), fremd_prüfer_wert_nativ_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Schablonen als Wert in der VM (wie nativ, -O0/-O2)"), fremd_prüfer_wert_vm_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Fehlerkennung der C-Laufzeit (errno), nativ und VM"), fremd_prüfer_fehlerkennung_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Callbacks nativ (qsort/bsearch, gespeichert, nullbar, fremder Faden)"), fremd_prüfer_rückruf_nativ_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Callbacks in der VM (wie nativ, fremder Faden und Fehler beenden den Prozess)"), fremd_prüfer_rückruf_vm_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: C-Funktionszeiger 'fremd (…)' nativ (Tabelle, Schablonen als Wert, null, -O0/-O2)"), fremd_prüfer_zeiger_nativ_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: C-Funktionszeiger 'fremd (…)' in der VM und Diagnosen"), fremd_prüfer_zeiger_vm_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: variadische C-Funktionen nativ (Promotionen, Spreizung, AL, -O0/-O2)"), fremd_prüfer_variadisch_nativ_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: dieselbe C-Bibliothek in der VM (-O0/-O2)"), fremd_prüfer_vm_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: »#!« mit und ohne Erlaubnis, abweichendes Ziel"), fremd_prüfer_erstellungszeit_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: REPL behält Bibliotheken über Zeilen, ohne Erlaubnis nie"), fremd_prüfer_repl_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Diagnose für jeden verbotenen Fall"), fremd_prüfer_diagnosen_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Option[*T] ist ein Zeiger (VM)"), fremd_prüfer_nische_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: VM erkennt erreichbare fremde Aufrufe"), fremd_prüfer_erreichbarkeit_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Auflösung der Bibliotheksnamen & C-Typen je Ziel"), fremd_prüfer_bibliotheken_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: umgebung in R15, Laufzeitzustand je Faden"), fremd_prüfer_umgebung_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Export-Laufzeit (einmaliges __init, lazy Fäden, Aufräumhook)"), fremd_prüfer_export_laufzeit_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Export nativ (--bib DLL/.lib, -c statisch, 2. Faden, SysV & Grenzen)"), fremd_prüfer_export_nativ_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Export --dekl (C-Header mit structs, Varianten, Option & Clang-Bau)"), fremd_prüfer_export_dekl_prüfen, ausgabe);
    fremd_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fremd: Vereinigungen per Zeiger, Wert (ABI nativ & VM) & --dekl C-union"), fremd_prüfer_vereinigung_und_dekl_prüfen, ausgabe);
}

// Schablonen als Wert (k/ffi.md 5.4), nativ: Größen 1 bis 24 Byte mit Ganzzahlen, float, double und gemischt,
// als Argument, als Rückgabe und beides; -O0 und -O2. C wird mit Clang übersetzt und ist die Referenz.
Prüfung_Ergebnis
fremd_prüfer_wert_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_fremd_wert_c_quelle, .größe = (g32)strlen(qs_fremd_wert_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_w.c"), inhalt), "C-Quelle schreiben");
    const char* args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_fremd_w.c", "-o", "e/qs_fremd_w.obj"};
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "C-Bibliothek übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd_w.exe";
#else
    const char* exe = "e/qs_fremd_w";
#endif
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd_w.sss"),
            bis_text((char*)qs_fremd_wert_programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für das Wert-Programm fehlt");
        char ausgabe[1024] = {0};
        code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Wert-Programm verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Wert-Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_w.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_w.obj"));
    qs_fremd_nebendateien_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Callbacks (k/ffi.md 5.5), nativ: qsort/bsearch aus der C-Laufzeit, gespeicherte und nullbare Callbacks,
// schmale Ganzzahlen, D32 und D64, Callback ruft fremden Code; -O0 und -O2. Ein Callback aus einem
// fremden Faden beendet das Programm mit Meldung und Exitcode 1.
Prüfung_Ergebnis
fremd_prüfer_rückruf_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_fremd_rückruf_c_quelle, .größe = (g32)strlen(qs_fremd_rückruf_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_r.c"), inhalt), "C-Quelle schreiben");
    const char* args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_fremd_r.c", "-o", "e/qs_fremd_r.obj"};
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "C-Bibliothek übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd_r.exe";
#else
    const char* exe = "e/qs_fremd_r";
#endif
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd_r.sss"),
            bis_text((char*)qs_fremd_rückruf_programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für das Callback-Programm fehlt");
        char ausgabe[1024] = {0};
        code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Callback-Programm verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Callback-Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd_r.sss"),
        bis_text((char*)qs_fremd_rückruf_faden_programm), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR für den Callback aus dem fremden Faden fehlt");
    char faden_ausgabe[1024] = {0};
    code = -1;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, faden_ausgabe, (g64)sizeof(faden_ausgabe)),
        "Programm mit Callback aus dem fremden Faden verknüpfen");
    TEST_ANNAHME_GL_G32(1, code, "Callback aus dem fremden Faden muss das Programm beenden");
    TEST_ANNAHME(strstr(faden_ausgabe, "kein SSS ausf") != NULL, "Meldung zum fremden Faden fehlt");
    TEST_ANNAHME(strstr(faden_ausgabe, "4711") == NULL, "Das Programm darf nach dem Fehler nicht weiterlaufen");

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_r.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_r.obj"));
    qs_fremd_nebendateien_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// C-variadische Routinen (k/ffi.md 5.3), nativ: Win64 und SysV (`AL`), -O0 und -O2
Prüfung_Ergebnis
fremd_prüfer_variadisch_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    TEST_ANNAHME(qs_fremd_c_quelle_schreiben(&bs), "C-Quelle schreiben");
    const char* args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_fremd_c.c", "-o", "e/qs_fremd_c.obj"};
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "C-Bibliothek übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd_va.exe";
#else
    const char* exe = "e/qs_fremd_va";
#endif
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd_va.sss"),
            bis_text((char*)qs_fremd_variadisch_programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für das variadische Programm fehlt");
        char ausgabe[1024] = {0};
        code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Variadisches Programm verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Variadisches Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_c.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_c.obj"));
    qs_fremd_nebendateien_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fremd_prüfer_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    TEST_ANNAHME(qs_fremd_c_quelle_schreiben(&bs), "C-Quelle schreiben");
    const char* args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_fremd_c.c", "-o", "e/qs_fremd_c.obj"};
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "C-Bibliothek übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd.exe";
#else
    const char* exe = "e/qs_fremd";
#endif
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_fremd.sss"), bis_text((char*)qs_fremd_programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für das fremde Programm fehlt");
        char ausgabe[1024] = {0};
        code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Fremdes Programm verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Fremdes Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_fremd.sss"), bis_text((char*)qs_fremd_null_programm), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR für die Nullprüfung fehlt");
    char ausgabe[1024] = {0};
    code = -1;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
        "Programm zur Nullprüfung verknüpfen");
    TEST_ANNAHME_GL_G32(1, code, "Null für *T muss eine Panik auslösen");
    TEST_ANNAHME(strstr(ausgabe, "qs_null") != NULL, "Panik muss die Routine nennen");

    modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd.sss"), bis_text((char*)qs_fremd_feld_null[0].programm),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2);
    TEST_ANNAHME(modul != NULL, "IR für die Nullprüfung eines Felds fehlt");
    code = -1;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
        "Programm zur Nullprüfung eines Felds verknüpfen");
    TEST_ANNAHME_GL_G32(1, code, "Null in einem *T-Feld muss beim Lesen eine Panik auslösen");
    TEST_ANNAHME(strstr(ausgabe, "4711") != NULL && strstr(ausgabe, "Paar/p") != NULL, "Panik muss das Feld nennen");

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_c.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_c.obj"));
    qs_fremd_nebendateien_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Prüft Syntax und Semantik; liefert, ob eine Meldung `teil` enthält (teil == NULL: ob fehlerfrei)
static w32
qs_fremd_meldet(BIS_betriebssystem_t bs, const char* quelle, const char* teil)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    BIS_text_t datei = bis_text("e/qs_fremd_diagnose.sss");

    SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    spf_diagnostik_übernehmen(&sp, diag, &lex->diagnostik);
    SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);
    spf_diagnostik_übernehmen(&sp, diag, &syn->diagnostik);

    SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
    sem_system_zone_init(&sp, system);
    SEM_t* sem = sem_neu(&sp, asb, system, global);
    sem_starten(&sch, sem, false);
    spf_diagnostik_übernehmen(&sp, diag, sem->diagnostik);

    w32 verboten = teil != NULL && teil[0] == '!'; // »!Text«: kein Fehler, und auch keine Warnung mit diesem Text
    w32 erg = (teil == NULL || verboten) && !spf_diagnostik_hat_fehler(*diag);
    g32 anzahl = bis_feld_anzahl(diag->meldungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        if (teil != NULL && m->fehler != NULL)
        {
            char text[1024];
            snprintf(text, sizeof(text), "%.*s", (int)m->fehler->text.größe, m->fehler->text.daten);
            erg = verboten ? erg && strstr(text, teil + 1) == NULL : erg || strstr(text, teil) != NULL;
        }
    }
    if (!erg)
    {
        fprintf(stderr, "\n  nicht wie erwartet (%s): %s\n", teil != NULL ? teil : "fehlerfrei", quelle);
    }
    // Der größte Fall lädt ganz std/wieland und braucht 735 MiB. Weit mehr heißt: eine Rekursion ohne wirksame
    // Grenze (sss-oo2g)
    g64 belegt_mib = bis_speicher_statistik(&sp).gesamt_reserviert >> 20;
    if (belegt_mib > 2048)
    {
        fprintf(stderr, "\n  braucht %lld MiB: %s\n", (long long)belegt_mib, quelle);
        erg = false;
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

#define QS_B "C || #bibliothek »c«.\n"

Prüfung_Ergebnis
fremd_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const fälle[][2] = {
        { QS_B "fremd C { f || (t | Text). }", "'Text' wird nicht umgewandelt" },
        { QS_B "fremd C { f || (b | Bool). }", "'Bool' ist in SSS 4 Byte" },
        { QS_B "fremd C { f || () -> Bool. }", "'Bool' ist in SSS 4 Byte" },
        { QS_B "fremd C { f || (z | []G32). }", "nur per Zeiger" },
        { QS_B "fremd C { f || (z | *[]G32). }", "Eine Folge" },
        { QS_B "V || vertrag { M || (*ego). }\nfremd C { f || (z | *dyn V). }", "'*dyn' ist kein C-Typ" },
        { QS_B "fremd C { f || (x | G128). }", "128-Bit" },
        { QS_B "fremd C { f || () -> (G32; G32). }", "nur einen Rückgabewert" },
        { QS_B "fremd C { f || (x | ..G32). }", "kein C-Typ" },
        // Variadische C-Funktionen `name | ...` (k/ffi.md 5.3)
        { QS_B "fremd C { f || (a | G32; args | ...) -> G32. g || (args | ...) -> G32. }\n"
          "R || () -> G32 { x | G32 = 1. ergo f(x; 2; 3000000000; 2,5; &x) + g() + g(1). }", NULL },
        { QS_B "fremd C { f || (a | G32; args | ...) -> G32. }\n"
          "R || () -> G32 { a | [3]G32. ergo f(1; ..a). }", NULL },
        { QS_B "fremd C { f || (puffer | [*]N8; n | N64; fmt | [*]N8; args | ...) -> G32. }\n"
          "R || () -> G32 { b | [32]N8. ergo f(b/daten; 32; »%d %f«/daten; 1; 2,5). }", NULL },
        { QS_B "fremd C { f || (args | ...; y | G32). }", "muss der letzte sein" },
        { QS_B "fremd C { f || (a | ...; b | ...). }", "muss der letzte sein" },
        { "R || (x | ...) { }", "nur in Routinen eines 'fremd'-Blocks" },
        { QS_B "fremd C { f || (a | G32; args | ...). }\nR || () { f(1; »a«). }", "'Text' wird nicht umgewandelt" },
        { QS_B "fremd C { f || (a | G32; args | ...). }\nR || () { f(1; wahr). }", "'Bool' ist in SSS 4 Byte" },
        { QS_B "fremd C { f || (a | G32; args | ...). }\nR || (w | ..G32) { f(1; ..w). }", "Felder fester Länge" },
        { QS_B "fremd C { f || (a | G32; args | ...). }\nR || () { z | [2]G32. f(1; ..z; 3). }", "letzte Argument" },
        // Export als C-Bibliothek (k/ffi.md 5.6)
        { "A || (a | G32; b | G32) -> G32 #export »addiere« { ergo a + b. }\nB || () #export { }\nP || (p | *G32) -> D64 #export { ergo 1,0. }", NULL },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\nO || (p | Option[*G32]; n | N64) -> Option[*G32] #export { ergo p. }", NULL },
        { "V || variante(G32) { A. B. }\nF || (a | G32) -> V #export { ergo V/A. }", NULL },
        { "A || (a | G32) -> G32 #export.", "braucht eine Routine mit Rumpf" },
        { "S || schablone { a | G32. }\nimpl S { M || () -> G32 #export { ergo 1. } }", "nur für eine Routine auf der obersten Ebene" },
        { "R || () { Q || () #export { } }", "nur für eine Routine auf der obersten Ebene" },
        { "T || (a | ?X) -> X #export { ergo a. }", "generische Routine" },
        { "A || (t | Text) #export { }", "'Text' wird nicht umgewandelt" },
        { "A || (b | Bool) #export { }", "'Bool' ist in SSS 4 Byte" },
        { "A || () -> Bool #export { ergo wahr. }", "'Bool' ist in SSS 4 Byte" },
        { "V || variante(G32) { A. B. }\nF || (v | V) #export { }", "unbekannte Werte" },
        { "S || schablone { a | G32. }\nF || (s | S) #export { }", "in einem Callback oder Export" },
        { "S || schablone { a | G32. }\nF || () -> S #export { ergo { /a = 1 }. }", "in einem Callback oder Export" },
        { "F || () -> (G32; G32) #export { ergo 1; 2. }", "höchstens einen Rückgabewert" },
        { "F || (w | ..G32) #export { }", "variadischer Parameter" },
        { "F || () #export »a b« { }", "ASCII-Bezeichner" },
        { "F || () #export »sss_x« { }", "ASCII-Bezeichner" },
        { "F || () #export »f« { }\nG || () #export »f« { }", "schon für einen anderen Export vergeben" },
        { "F || () #export { }\nG || () #export »F« { }", "schon für einen anderen Export vergeben" },
        { "C || #bibliothek »c«.\nfremd C { f || () #export. }", "" },
        // Callbacks (k/ffi.md 5.5)
        { QS_B "V || (a | *G32; b | *G32) -> G32 { ergo 0. }\nfremd C { sort || (f | (*G32; *G32) -> G32). }\nR || () { sort(V). }", NULL },
        { QS_B "V || (a | *G32) { }\nfremd C { f || (cb | (*G32) -> Einheit). }\nR || () { f(V). }", NULL },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n" QS_B "V || (a | *G32) -> G32 { ergo 0. }\nfremd C { f || (cb | Option[(*G32) -> G32]). }\nR || () { f(/Nichts). f(/Etwas(V)). }", NULL },
        { QS_B "V || variante(G32) { A. B. }\nfremd C { f || (cb | (V) -> G32). }", "unbekannte Werte" },
        { QS_B "S || schablone { a | G32. }\nfremd C { f || (cb | (S) -> G32). }", "in einem Callback" },
        { QS_B "S || schablone { a | G32. }\nfremd C { f || (cb | (*S) -> S). }", "in einem Callback" },
        { QS_B "fremd C { f || (cb | (Bool) -> G32). }", "'Bool' ist in SSS 4 Byte" },
        { QS_B "fremd C { f || () -> (G32) -> G32. }", "C kann keine Routine liefern" },
        { QS_B "S || schablone { f | (G32) -> G32. }\nfremd C { g || (s | *S). }", "nur direkt als Parameter" },
        { QS_B "fremd C { f || (cb | (*G32; *G32) -> G32). }\nR || (v | (*G32; *G32) -> G32) { f(v). }", "benannte Routine" },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n" QS_B "fremd C { f || (cb | Option[(G32) -> G32]). }\nR || (o | Option[(G32) -> G32]) { f(o). }", "benannte Routine" },
        { QS_B "fremd C { g || (a | G32) -> G32. f || (cb | (G32) -> G32). }\nR || () { f(g). }", "fremde Routine" },
        // Schablone als Wert (k/ffi.md 5.4)
        { QS_B "S || schablone { a | G32. b | D32. }\nfremd C { f || (s | S) -> S. g || (a | S; b | S; c | *S) -> D64. }\nR || () { s | S. s = f(s). }", NULL },
        { QS_B "S || schablone { a | G32. }\nfremd C { f || (s | S). }", NULL },
        { QS_B "S || schablone { }\nfremd C { f || (s | S). }", "leere Schablone" },
        { QS_B "S || schablone { }\nfremd C { f || () -> S. }", "leere Schablone" },
        { QS_B "S || schablone { b | Bool. }\nfremd C { f || (s | S). }", "'Bool' ist in SSS 4 Byte" },
        { QS_B "S || schablone { t | Text. }\nfremd C { f || () -> S. }", "'Text' wird nicht umgewandelt" },
        { QS_B "S || schablone { z | []G32. }\nfremd C { f || (s | S). }", "Eine Folge" },
        { QS_B "V || variante(G32) { A. B. }\nS || schablone { v | V. a | G32. }\nfremd C { f || (s | S). }", NULL },
        { QS_B "V || variante(G32) { A. B. }\nS || schablone { v | V. a | G32. }\nfremd C { f || () -> S. }", "keine Variante als Feld" },
        { QS_B "V || variante(G32) { A. B. }\nT || schablone { v | [2]V. }\nS || schablone { t | T. }\nfremd C { f || () -> S. }", "keine Variante als Feld" },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n" QS_B "S || schablone { p | Option[*G32]. a | G32. }\nfremd C { f || () -> S. }", NULL },
        { QS_B "S || schablone { a | G32. }\nfremd C { f || (a | G32; args | ...). }\nR || () { s | S. f(1; s). }", "als variables Argument" },
        { QS_B "S || schablone { a | [40]G64. }\nfremd C { f || (a | S; b | S; c | S; d | S; e | S; g | S; h | S; i | S). }", "Zu viele Argumente" },
        { QS_B "S || schablone { a | Bool. }\nfremd C { f || (s | *S). }", "'Bool' ist in SSS 4 Byte" },
        { QS_B "S || schablone { t | Text. }\nfremd C { f || (s | *S). }", "'Text' wird nicht umgewandelt" },
        { QS_B "V || variante(G32) { A. B | G32. }\nfremd C { f || (v | V). }", "festem Tag-Typ" },
        { QS_B "V || variante { A. B. }\nfremd C { f || (v | V). }", "festem Tag-Typ" },
        { QS_B "V || variante(G32) { A. B. }\nfremd C { f || () -> V. }", "als Ganzzahl" },
        { QS_B "V || variante(G32) { A. B. }\nfremd C { f || (v | *V). }", "unbekannte Variantenwerte" },
        { QS_B "V || variante(G32) { A. B. }\nS || schablone { v | V. }\nfremd C { f || (s | *S). }", "unbekannte Variantenwerte" },
        { "fremd Nix { f || (). }", "#bibliothek" },
        { QS_B "G || fremd typ.\nfremd C { f || (g | G). }", "nur direkt hinter '*'" },
        { "G || fremd typ.\nS || schablone { g | G. }", "nur direkt hinter '*'" },
        { "G || fremd typ.\nR || (g | [*]G) { }", "nur direkt hinter '*'" },
        { QS_B "fremd C { f || () { } }", "nur Routinen ohne Rumpf" },
        { QS_B "R || () { fremd C { f || (). } }", "nur auf Dateiebene" },
        { "C || #bibliothek »-evil«.", "Shell-Sonderzeichen" },
        { "C || #bibliothek »a&b«.", "Shell-Sonderzeichen" },
        { QS_B "fremd C { f || () = »sss_rt_init«. }", "ASCII-Bezeichner" },
        { QS_B "fremd C { f || () = »a b«. }", "ASCII-Bezeichner" },
        { QS_B "fremd C { Ausführen || (). }", "Startroutine braucht einen Rumpf" },
        { QS_B "G || fremd typ.\nH || fremd typ.\nfremd C { f || (g | *G). }\nR || (h | *H) { f(h). }", "" },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n" QS_B "G || fremd typ.\nfremd C { f || (g | *G) -> *G. h || (g | Option[*G]; z | [*]N8; a | *[*]N8) -> D32. }", NULL },
        // `Name || #bibliothek`: kein Wert und ohne Mitglieder, gerufen wird ohne Vorsilbe (sss-42nv)
        { QS_B "fremd C { abs || (x | G32) -> G32. }\nR || () -> G32 { ergo abs(1). }", NULL },
        { QS_B "fremd C { abs || (x | G32) -> G32. }\nR || () -> G32 { ergo C/abs(1). }", "ruft man ohne »C/«" },
        { QS_B "R || () { C/gibtsnicht(1). }", "ruft man ohne »C/«" },
        { QS_B "fremd C { abs || (x | G32) -> G32. }\nR || () { y |= C/abs. }", "ruft man ohne »C/«" },
        { QS_B "R || () { y |= C. }", "benennt nur die Bibliothek" },
        { QS_B "F || (x | G32) { }\nR || () { F(C). }", "benennt nur die Bibliothek" },
        // Benannter Bereich `Name || fremd »…« { … }`
        { "C || fremd »c« { abs || (x | G32) -> G32. }\nD || fremd »c« { abs || (x | G32) -> G32. }\n"
          "abs || (x | G32) -> G32 { ergo x. }\nR || () -> G32 { ergo C/abs(1) + D/abs(2) + abs(3). }", NULL },
        { "C || fremd »c« { abs || (x | G32) -> G32. }\nmit C.\nR || () -> G32 { ergo abs(1). }", NULL },
        { "C || fremd »c« { abs || (x | G32) -> G32. }\nR || () -> G32 { mit C. ergo abs(1). }", NULL },
        { "C || fremd »c« { }", NULL },
        { "C || fremd »c« { abs || (x | G32) -> G32. }\nR || () -> G32 { ergo abs(1). }", "abs" },
        { "C || fremd »c« { abs || (x | G32) -> G32. }\nR || () -> G32 { ergo C/labs(1). }", "labs" },
        { "C || fremd »c« { f || (). f || (). }", "'f'" },
        { "C || fremd »c« { f || (). }\nC || fremd »c« { g || (). }", "'C'" },
        { "C || fremd »c« { abs || (x | G32) -> G32. }\nabs || () { }\nmit C.", "bereits sichtbar" },
        { "C || fremd »c« { f || (). }\nfremd C { g || (). }", "#bibliothek" },
        { "C || fremd »c« { f || (b | Bool). }", "'Bool' ist in SSS 4 Byte" },
        { "C || fremd »c« { f || () { } }", "nur Routinen ohne Rumpf" },
        { "C || fremd »c« { Ausführen || (). }", "Startroutine braucht einen Rumpf" },
        { "C || fremd »-evil« { }", "Shell-Sonderzeichen" },
        { "C || fremd c { f || (). }", "Name || fremd »bibliothek«" },
        { "R || () { C || fremd »c« { f || (). } }", "nur auf Dateiebene" },
    };

    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        if (!qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]))
        {
            fprintf(stderr, "\n  Fall %zu: erwartet »%s« für:\n%s\n", i, fälle[i][1] != NULL ? fälle[i][1] : "(keine Meldung)", fälle[i][0]);
        }
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fremd_prüfer_nische_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    // Die umgekehrte Reihenfolge der Einträge prüft die Tag-Berechnung
    const char* quelle =
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Rück[T] || variante { Voll | T. Leer. }\n"
        "S || schablone { a | Option[*G32]. b | Option[*G32]. }\n"
        "Suche || (z | *G32; j | Bool) -> Option[*G32] { wenn j { ergo /Etwas(z). } ergo /Nichts. }\n"
        "Zahl || (o | Option[*G32]) -> G32 { weiche o { /Etwas(z) => { ergo *z. } /Nichts => { ergo 1. } } }\n"
        "Anders || (o | Rück[*G32]) -> G32 { weiche o { /Voll(z) => { ergo *z. } /Leer => { ergo 2. } } }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  x | G32 = 40.\n"
        "  s | S.\n"
        "  r | G32 = Zahl(s/a).\n"
        "  s/b = /Etwas(&x).\n"
        "  r += Zahl(s/b) + Zahl(Suche(&x; wahr)) + Zahl(Suche(&x; unwahr)).\n"
        "  v | Rück[*G32] = /Leer.\n"
        "  r += Anders(v).\n"
        "  v = /Voll(&x).\n"
        "  r += Anders(v).\n"
        "  ergo r.\n"
        "}\n";

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_nische.sss"), bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für die Nische fehlt");
        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, diag);
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        SPF_backend_optionen_t opt = {0};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");
        TEST_ANNAHME_GL_G32(124, (g32)erg.rückgabe_ganz, "1+40+40+1+2+40");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fremd_prüfer_erreichbarkeit_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    const char* ungenutzt =
        QS_B "fremd C { abs || (x | G32) -> G32. }\n"
        "Selten || () -> G32 { ergo abs(-1). }\n"
        "Ausführen || () -> G32 { ergo 5. }\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_ungenutzt.sss"), bis_text((char*)ungenutzt), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    TEST_ANNAHME(spf_ir_fremd_erreichbar(&sp, modul, modul->haupt_routine_id) == NULL,
        "Ein nicht erreichbarer fremder Aufruf darf nicht stören");
    SPF_ir_routine_t* selten = spf_ir_routine_suchen(modul, bis_text("Selten"));
    TEST_ANNAHME(selten != NULL && spf_ir_fremd_erreichbar(&sp, modul, selten->id) != NULL,
        "Von 'Selten' aus ist er erreichbar");

    // Zur Laufzeit meldet die VM den Aufruf selbst (REPL, #!)
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME(art != NULL, "VM-Übersetzung mit fremden Routinen");
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Selten"), opt);
    TEST_ANNAHME(!erg.erfolgreich, "Fremder Aufruf muss in der VM scheitern");

    // Ebenso im benannten Bereich
    const char* im_bereich =
        "C || fremd »c« { abs || (x | G32) -> G32. }\n"
        "Ausführen || () -> G32 { ergo C/abs(-1). }\n";
    modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_bereich.sss"), bis_text((char*)im_bereich), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR für den Bereich fehlt");
    TEST_ANNAHME(spf_ir_fremd_erreichbar(&sp, modul, modul->haupt_routine_id) != NULL,
        "Erreichbarkeit im benannten Bereich");

    // Auch über eine Methode eines '*dyn'-Wertes
    const char* über_dyn =
        QS_B "fremd C { abs || (x | G32) -> G32. }\n"
        "V || vertrag { M || (*ego) -> G32. }\n"
        "S || schablone { a | G32. }\n"
        "impl V für S { M || (*ego) -> G32 { ergo abs(ego/a). } }\n"
        "Rufe || (v | *dyn V) -> G32 { ergo v/M(). }\n"
        "Ausführen || () -> G32 { s | S = { /a = -1 }. ergo Rufe(&s). }\n";
    modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_dyn.sss"), bis_text((char*)über_dyn), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR für *dyn fehlt");
    TEST_ANNAHME(spf_ir_fremd_erreichbar(&sp, modul, modul->haupt_routine_id) != NULL,
        "Erreichbarkeit über VTable");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fremd_prüfer_bibliotheken_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    BIS_text_t leer = {.daten = "x", .größe = 1};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qsdaneben.lib"), leer), "Datei anlegen");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/libqsdaneben.so"), leer), "Datei anlegen");

    struct { const char* name; w32 win; const char* erwartet; } fälle[] = {
        {"c", true, ""},
        {"c", false, "-lm"},
        {"qsdaneben", true, "e/qsdaneben.lib"},
        {"qsdaneben", false, "e/libqsdaneben.so"},
        {"user32", true, "-luser32"},
        {"./qsdaneben.lib", true, "e/./qsdaneben.lib"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SPF_ir_bibliothek_t b = {.name = bis_text((char*)fälle[i].name), .quelldatei = bis_text("e/prog.sss")};
        BIS_text_t arg = x64_bibliothek_argument(&sp, &bs, &b, fälle[i].win);
        if (!bis_text_ist_gleich(arg, bis_text((char*)fälle[i].erwartet)))
        {
            fprintf(stderr, "\n  %s: '%.*s' statt '%s'\n", fälle[i].name, (int)arg.größe, arg.daten, fälle[i].erwartet);
            TEST_ANNAHME(false, "Linker-Argument falsch");
        }
    }
    bis_bs_datei_löschen(&bs, bis_text("e/qsdaneben.lib"));
    bis_bs_datei_löschen(&bs, bis_text("e/libqsdaneben.so"));

    // »std/c.sss« folgt der Zielplattform
    for (g32 sysv = 0; sysv < 2; ++sysv)
    {
        SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
        sch.ziel_sysv = sysv;
        BIS_text_t datei = bis_text("e/qs_ctypen.sss");
        SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text("#import \"std/c.sss\".\n"));
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
        SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
        SYN_asb_t* asb = spf_syn_starten(syn, 0);
        SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
        SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
        sem_system_zone_init(&sp, system);
        SEM_t* sem = sem_neu(&sp, asb, system, global);
        sem_starten(&sch, sem, false);
        SEM_symbol_t* clang = spf_sem_zone_symbol_suchen(sem->global, bis_text("CLang"), true);
        TEST_ANNAHME(clang != NULL && clang->datentyp != NULL, "CLang fehlt");
        TEST_ANNAHME_GL_G32(sysv ? 8 : 4, (g32)clang->datentyp->größe, "Breite von CLang");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Fragt die Stapelmarke der Laufzeit aus einem zweiten Faden ab
static const char qs_faden_c_quelle[] =
    "extern long long sss_rt_marke_laden(void);\n"
    "static long long ergebnis = -1;\n"
    "#ifdef _WIN32\n"
    "__declspec(dllimport) void* __stdcall CreateThread(void*, unsigned long long,\n"
    "  unsigned long (__stdcall*)(void*), void*, unsigned long, unsigned long*);\n"
    "__declspec(dllimport) unsigned long __stdcall WaitForSingleObject(void*, unsigned long);\n"
    "__declspec(dllimport) int __stdcall CloseHandle(void*);\n"
    "static unsigned long __stdcall lauf(void* p) { (void)p; ergebnis = sss_rt_marke_laden(); return 0; }\n"
    "long long qs_marke_im_faden(void) {\n"
    "  void* f = CreateThread(0, 0, lauf, 0, 0, 0); if (!f) return -1;\n"
    "  WaitForSingleObject(f, 0xFFFFFFFFu); CloseHandle(f); return ergebnis; }\n"
    "#else\n"
    "typedef unsigned long faden_t;\n"
    "int pthread_create(faden_t*, const void*, void* (*)(void*), void*);\n"
    "int pthread_join(faden_t, void**);\n"
    "static void* lauf(void* p) { ergebnis = sss_rt_marke_laden(); return p; }\n"
    "long long qs_marke_im_faden(void) {\n"
    "  faden_t f; if (pthread_create(&f, 0, lauf, 0)) return -1; pthread_join(f, 0); return ergebnis; }\n"
    "#endif\n"
    "long long qs_marke_hier(void) { return sss_rt_marke_laden(); }\n";

// Viele lebende Werte zwingen die Registerallokation, ohne R15 auszukommen
static const char qs_umgebung_programm[] =
    "Q || #bibliothek »./qs_faden.obj«.\n"
    "C || #bibliothek »c«.\n"
    "fremd C { abs || (x | G32) -> G32. }\n"
    "fremd Q { qs_marke_im_faden || () -> G64.  qs_marke_hier || () -> G64. }\n"
    "#umgebung stufe | G32 = 1.\n"
    "Lies || () -> G32 { ergo abs(-umgebung/stufe). }\n"
    "Früh || () -> G32 { mit umgebung/stufe = 7 { ergo Lies(). } ergo 0. }\n"
    "Druck || (n | G32) -> G32\n"
    "{\n"
    "  a |= Lies() + n. b |= a + Lies(). c |= b + Lies(). d |= c + Lies(). e |= d + Lies().\n"
    "  f |= e + Lies(). g |= f + Lies(). h |= g + Lies(). i |= h + Lies(). j |= i + Lies().\n"
    "  ergo a + b + c + d + e + f + g + h + i + j + umgebung/stufe.\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  annahme(qs_marke_hier() > 0).\n"
    "  annahme(qs_marke_im_faden() == 0).\n"
    "  r | G32 = Lies().\n"
    "  mit umgebung/stufe = 3\n"
    "  {\n"
    "    r = r * 10 + Lies().\n"
    "    mit umgebung/stufe = 5 { r = r * 10 + Lies(). }\n"
    "    r = r * 10 + Lies().\n"
    "    annahme(Druck(0) == 168).\n"
    "  }\n"
    "  r = r * 10 + Früh().\n"
    "  r = r * 10 + Lies().\n"
    "  annahme(r == 135371).\n"
    "  i | G32 = 0.\n"
    "  solange i < 2 { mit umgebung/stufe = 9 { i += 1. wenn i == 2 { raus. } weiter. } }\n"
    "  annahme(Lies() == 1).\n"
    "  #ausgabe 815\n"
    "  ergo 0.\n"
    "}\n";

Prüfung_Ergebnis
fremd_prüfer_umgebung_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_faden_c_quelle, .größe = (g32)strlen(qs_faden_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_faden.c"), inhalt), "C-Quelle schreiben");
    const char* args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_faden.c", "-o", "e/qs_faden.obj"};
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Faden-Bibliothek übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_umgebung.exe";
#else
    const char* exe = "e/qs_umgebung";
#endif
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    // Einmal mit q/rt/sss_rt.c, einmal mit der eingebetteten Ersatzlaufzeit
    for (g32 i = 0; i < 4; ++i)
    {
        BIS_betriebssystem_t lauf_bs = bis_bs();
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, lauf_bs, bis_text("e/qs_umgebung.sss"), bis_text((char*)qs_umgebung_programm),
            SPF_SICHERHEIT_DEBUG, stufen[i % 2]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        if (i >= 2)
        {
            lauf_bs.DateiExistiert = qs_x64_datei_existiert_nie;
        }
        char ausgabe[1024] = {0};
        code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &lauf_bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "umgebung-Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "815") != NULL, "Ausgabe fehlt");
    }
    bis_bs_datei_löschen(&bs, bis_text("e/qs_faden.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_faden.obj"));

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Übersetzt `quelle` und führt »Ausführen« in der VM aus
static SPF_backend_ergebnis_t
qs_fremd_vm_lauf(
    BIS_speicher_t* sp,
    BIS_betriebssystem_t bs,
    const char* quelle,
    SPF_opt_stufe_e stufe,
    SPF_fremd_t* fremd,
    char* ausgabe,
    g64 ausgabe_größe)
{
    SPF_backend_ergebnis_t erg = {0};
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        sp, bs, bis_text("e/qs_fremd.sss"), bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, stufe);
    SPF_backend_t vm = spf_vm_backend();
    void* art = modul != NULL ? vm.Übersetzen(sp, modul, spf_diagnostik(sp)) : NULL;
    if (art == NULL)
    {
        erg.fehler_text = bis_text("Übersetzen fehlgeschlagen");
        return erg;
    }
    SPF_ausgabe_puffer_t puffer = {0};
    bis_sf_init(&puffer);
    SPF_backend_optionen_t opt = {.ausgabe_puffer = &puffer, .fremd = fremd};
    erg = vm.Ausführen(sp, art, bis_text("Ausführen"), opt);
    g64 n = 0;
    for (; n < (g64)bis_sf_anzahl(&puffer) && n + 1 < ausgabe_größe; ++n)
    {
        ausgabe[n] = bis_sf_wert(&puffer, n);
    }
    ausgabe[n] = '\0';
    return erg;
}

static w32
qs_fremd_text_enthält(BIS_text_t text, const char* teil)
{
    char puffer[1024];
    snprintf(puffer, sizeof(puffer), "%.*s", (int)text.größe, text.daten != NULL ? text.daten : "");
    w32 erg = strstr(puffer, teil) != NULL;
    if (!erg)
    {
        fprintf(stderr, "\n  '%s' fehlt in: %s\n", teil, puffer);
    }
    return erg;
}

// Ersetzt im Programm die Objektdatei durch den Grundnamen der gemeinsamen Bibliothek
static const char*
qs_fremd_für_vm(BIS_speicher_t* sp, const char* quelle)
{
    const char* alt = "./qs_fremd_c.obj";
    const char* neu = "qs_fremd_vm";
    size_t länge = strlen(quelle);
    char* erg = sp->Anfordern(sp, (g64)länge + 1);
    size_t z = 0;
    for (const char* q = quelle; *q != '\0';)
    {
        if (strncmp(q, alt, strlen(alt)) == 0)
        {
            memcpy(erg + z, neu, strlen(neu));
            z += strlen(neu);
            q += strlen(alt);
        }
        else
        {
            erg[z++] = *q++;
        }
    }
    erg[z] = '\0';
    return erg;
}

// Schablonen als Wert (k/ffi.md 5.4) in der VM: dieselben 14 Formen und Ergebnisse wie nativ, -O0 und -O2
Prüfung_Ergebnis
fremd_prüfer_wert_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_fremd_wert_c_quelle, .größe = (g32)strlen(qs_fremd_wert_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_w.c"), inhalt), "C-Quelle schreiben");
#if defined(_WIN32) || defined(WIN32)
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "e/qs_fremd_w.c", "-o", "e/qs_fremd_wvm.dll"};
    g32 args_anzahl = 7;
#else
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "-fPIC", "e/qs_fremd_w.c", "-o", "e/libqs_fremd_wvm.so"};
    g32 args_anzahl = 8;
#endif
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, args_anzahl, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Gemeinsame Bibliothek übersetzen");

    // Der Bibliotheksname im Programm zeigt auf die gemeinsame Bibliothek statt auf die Objektdatei
    const char* alt = "./qs_fremd_w.obj";
    const char* neu = "qs_fremd_wvm";
    size_t länge = strlen(qs_fremd_wert_programm);
    char* programm = sp.Anfordern(&sp, (g64)länge + 1);
    size_t z = 0;
    for (const char* q = qs_fremd_wert_programm; *q != '\0';)
    {
        if (strncmp(q, alt, strlen(alt)) == 0)
        {
            memcpy(programm + z, neu, strlen(neu));
            z += strlen(neu);
            q += strlen(alt);
        }
        else
        {
            programm[z++] = *q++;
        }
    }
    programm[z] = '\0';

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    char ausgabe[1024];
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, programm, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(fremd);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "%s%.*s%s", "\n  ", (int)erg.fehler_text.größe, erg.fehler_text.daten, "\n");
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Lauf mit Schablonen als Wert");
        TEST_ANNAHME_GL_G32(0, (g32)erg.rückgabe_ganz, "Rückgabe wie nativ");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_w.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_wvm.dll"));
    bis_bs_datei_löschen(&bs, bis_text("e/libqs_fremd_wvm.so"));
    qs_fremd_nebendateien_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Die Fehlerkennung der C-Laufzeit (errno) über std/c.sss: nativ und in der VM, -O0 und -O2
Prüfung_Ergebnis
fremd_prüfer_fehlerkennung_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    static const char programm[] =
        "#import \"std/c.sss\".\n"
        "C || fremd »c« { sqrt || (x | D64) -> D64. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  CFehlerkennungSetzen(0).\n"
        "  annahme(CFehlerkennung() == 0).\n"
        "  C/sqrt(-1,0).\n"
        "  annahme(CFehlerkennung() == CFehler/EDOM).\n"
        "  CFehlerkennungSetzen(CFehler/ERANGE).\n"
        "  annahme(CFehlerkennung() == 34).\n"
        "  CFehlerkennungSetzen(CFehler/ENOENT).\n"
        "  annahme(CFehlerkennung() == 2 ∧ CFehler/EINVAL == 22).\n"
        "  #ausgabe 4711\n"
        "  ergo 0.\n"
        "}\n";

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    char ausgabe[1024];
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, programm, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(fremd);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "%s%.*s%s", "\n  ", (int)erg.fehler_text.größe, erg.fehler_text.daten, "\n");
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Lauf mit der Fehlerkennung");
        TEST_ANNAHME_GL_G32(0, (g32)erg.rückgabe_ganz, "Rückgabe 0");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd_fehler.exe";
#else
    const char* exe = "e/qs_fremd_fehler";
#endif
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_fremd_fehler.sss"), bis_text((char*)programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für die Fehlerkennung fehlt");
        char nativ_ausgabe[1024] = {0};
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, nativ_ausgabe, (g64)sizeof(nativ_ausgabe)),
            "Programm mit der Fehlerkennung verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", nativ_ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(nativ_ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Text mit allen Vorkommen von `alt` durch `neu` ersetzen (im Speicher `sp`)
static char*
qs_fremd_ersetzen(BIS_speicher_t* sp, const char* quelle, const char* alt, const char* neu)
{
    size_t z = 0;
    char* erg = sp->Anfordern(sp, (g64)(strlen(quelle) + 1) + 4096);
    for (const char* q = quelle; *q != '\0';)
    {
        if (strncmp(q, alt, strlen(alt)) == 0)
        {
            memcpy(erg + z, neu, strlen(neu));
            z += strlen(neu);
            q += strlen(alt);
        }
        else
        {
            erg[z++] = *q++;
        }
    }
    erg[z] = '\0';
    return erg;
}

// Callbacks (k/ffi.md 5.5) in der VM: dasselbe Programm und dieselben Ergebnisse wie nativ, -O0 und -O2.
// Ein Callback aus einem fremden Faden und ein Fehler im Callback beenden den Prozess: dafür läuft `sss` selbst.
Prüfung_Ergebnis
fremd_prüfer_rückruf_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_fremd_rückruf_c_quelle, .größe = (g32)strlen(qs_fremd_rückruf_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_r.c"), inhalt), "C-Quelle schreiben");
#if defined(_WIN32) || defined(WIN32)
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "e/qs_fremd_r.c", "-o", "e/qs_fremd_rvm.dll"};
    g32 args_anzahl = 7;
    const char* sss_exe = "e/sss.exe";
#else
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "-fPIC", "e/qs_fremd_r.c", "-o", "e/libqs_fremd_rvm.so"};
    g32 args_anzahl = 8;
    const char* sss_exe = "e/sss";
#endif
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, args_anzahl, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Gemeinsame Bibliothek übersetzen");

    const char* programm = qs_fremd_ersetzen(&sp, qs_fremd_rückruf_programm, "./qs_fremd_r.obj", "qs_fremd_rvm");
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    char ausgabe[1024];
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, programm, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(fremd);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "%s%.*s%s", "\n  ", (int)erg.fehler_text.größe, erg.fehler_text.daten, "\n");
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Lauf mit Callbacks");
        TEST_ANNAHME_GL_G32(0, (g32)erg.rückgabe_ganz, "Rückgabe wie nativ");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    // Prozessende: fremder Faden und Fehler im Callback
    static const char fehler_programm[] =
        "#import \"std/c.sss\".\n"
        "Rk || #bibliothek »qs_fremd_rvm«.\n"
        "fremd Rk { qs_cb_merken || (f | (G32) -> G32).  qs_cb_rufen || (x | G32) -> G32. }\n"
        "Kaputt || (x | G32) -> G32 { annahme(x == 0). ergo x. }\n"
        "Ausführen || () -> G32 { qs_cb_merken(Kaputt). qs_cb_rufen(5). #ausgabe 4711 ergo 0. }\n";
    const char* fälle[][2] = {
        {qs_fremd_ersetzen(&sp, qs_fremd_rückruf_faden_programm, "./qs_fremd_r.obj", "qs_fremd_rvm"), "kein SSS ausf"},
        {fehler_programm, "Annahme fehlgeschlagen"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_text_t text = {.daten = (char*)fälle[i][0], .größe = (g32)strlen(fälle[i][0])};
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_rf.sss"), text), "Programm schreiben");
        const char* sss_args[] = {sss_exe, "e/qs_fremd_rf.sss"};
        char prozess_ausgabe[2048] = {0};
        code = -1;
        TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, sss_args, 2, &code, prozess_ausgabe, (g64)sizeof(prozess_ausgabe), NULL),
            "sss ausführen");
        TEST_ANNAHME_GL_G32(1, code, "Der Fehler im Callback muss den Prozess mit 1 beenden");
        TEST_ANNAHME(strstr(prozess_ausgabe, fälle[i][1]) != NULL, "Meldung fehlt");
        TEST_ANNAHME(strstr(prozess_ausgabe, "4711") == NULL, "Das Programm darf nach dem Fehler nicht weiterlaufen");
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_r.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_rf.sss"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_rvm.dll"));
    bis_bs_datei_löschen(&bs, bis_text("e/libqs_fremd_rvm.so"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_rvm.exp"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_rvm.lib"));

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fremd_prüfer_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    TEST_ANNAHME(qs_fremd_c_quelle_schreiben(&bs), "C-Quelle schreiben");
#if defined(_WIN32) || defined(WIN32)
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "e/qs_fremd_c.c", "-o", "e/qs_fremd_vm.dll"};
    g32 args_anzahl = 7;
#else
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "-fPIC", "e/qs_fremd_c.c", "-o", "e/libqs_fremd_vm.so"};
    g32 args_anzahl = 8;
#endif
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, args_anzahl, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Gemeinsame Bibliothek übersetzen");

    const char* programm = qs_fremd_für_vm(&sp, qs_fremd_programm);
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    char ausgabe[1024];
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, programm, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(fremd);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "\n  %.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Lauf mit fremden Aufrufen");
        TEST_ANNAHME_GL_G32(0, (g32)erg.rückgabe_ganz, "Rückgabe wie nativ");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    // C-variadische Routinen (k/ffi.md 5.3): dieselben Ergebnisse wie nativ
    const char* va_programm = qs_fremd_für_vm(&sp, qs_fremd_variadisch_programm);
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* va_fremd = spf_fremd_erstellen(&sp);
        SPF_backend_ergebnis_t va_erg = qs_fremd_vm_lauf(&sp, bs, va_programm, stufen[i], va_fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(va_fremd);
        if (!va_erg.erfolgreich)
        {
            fprintf(stderr, "\n  %.*s\n", (int)va_erg.fehler_text.größe, va_erg.fehler_text.daten);
        }
        TEST_ANNAHME(va_erg.erfolgreich, "VM-Lauf mit variadischen fremden Aufrufen");
        TEST_ANNAHME_GL_G32(0, (g32)va_erg.rückgabe_ganz, "Rückgabe wie nativ");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
    SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, qs_fremd_für_vm(&sp, qs_fremd_null_programm),
        SPF_OPT_STUFE_O0, fremd, ausgabe, (g64)sizeof(ausgabe));
    TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, "qs_null"),
        "Null für *T muss wie nativ eine Panik auslösen");

    for (size_t i = 0; i < sizeof(qs_fremd_feld_null) / sizeof(qs_fremd_feld_null[0]); ++i)
    {
        const qs_fremd_feld_null_t* f = &qs_fremd_feld_null[i];
        SPF_fremd_t* feld_fremd = spf_fremd_erstellen(&sp);
        erg = qs_fremd_vm_lauf(&sp, bs, qs_fremd_für_vm(&sp, f->programm), SPF_OPT_STUFE_O0, feld_fremd, ausgabe,
            (g64)sizeof(ausgabe));
        spf_fremd_freigeben(feld_fremd);
        if (erg.erfolgreich != (f->feld == NULL))
        {
            fprintf(stderr, "\n  Fall %d: %.*s\n", (int)i, (int)erg.fehler_text.größe, erg.fehler_text.daten);
        }
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Kopieren und Adresse eines Felds prüfen nicht auf null");
        TEST_ANNAHME(erg.erfolgreich == (f->feld == NULL), "Null in einem *T-Feld fällt genau beim Lesen auf");
        TEST_ANNAHME(f->feld == NULL || qs_fremd_text_enthält(erg.fehler_text, f->feld), "Meldung nennt das Feld");
    }

    // Ohne Erlaubnis kein Aufruf
    erg = qs_fremd_vm_lauf(&sp, bs, programm, SPF_OPT_STUFE_O0, NULL, ausgabe, (g64)sizeof(ausgabe));
    TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, "nicht erlaubt"), "Erlaubnis fehlt");

    // C-Laufzeit, Zeiger außerhalb des VM-Speichers (malloc), Text/daten, Gleitkomma
    const char* c_laufzeit =
        "#import \"std/c.sss\".\n"
        "C || fremd »c« {\n"
        "  malloc || (n | CGröße) -> [*]N8.\n"
        "  free || (z | [*]N8).\n"
        "  strlen || (z | [*]N8) -> CGröße.\n"
        "  sqrt || (x | D64) -> D64.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "  z |= C/malloc(8).\n"
        "  z[0] = 65. z[1] = 66. z[2] = 0.\n"
        "  annahme(C/strlen(z) == 2 ∧ z[1] == 66).\n"
        "  C/free(z).\n"
        "  gruß |= »Hallo«.\n"
        "  annahme(C/strlen(gruß/daten) == 5 ∧ C/sqrt(81,0) == 9,0).\n"
        "  ergo 0.\n"
        "}\n";
    erg = qs_fremd_vm_lauf(&sp, bs, c_laufzeit, SPF_OPT_STUFE_O0, fremd, ausgabe, (g64)sizeof(ausgabe));
    if (!erg.erfolgreich)
    {
        fprintf(stderr, "\n  %.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
    }
    TEST_ANNAHME(erg.erfolgreich && erg.rückgabe_ganz == 0, "C-Laufzeit in der VM");

    // Nullzeiger bleibt auch ohne Grenzprüfung ein Laufzeitfehler
    const char* null_feld =
        "C || fremd »c« { abs || (x | G32) -> G32. }\n"
        "S || schablone { a | G64. b | G64. }\n"
        "Ausführen || () -> G32 { x |= C/abs(-1). z | *S = undefiniert. y |= z/b. ergo 0. }\n";
    erg = qs_fremd_vm_lauf(&sp, bs, null_feld, SPF_OPT_STUFE_O0, fremd, ausgabe, (g64)sizeof(ausgabe));
    TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, "Speicherzugriff"), "Nullseite");

    struct { const char* quelle; const char* meldung; } fehlerfälle[] = {
        {"Q || fremd »./qs_fremd_c.obj« { qs_i32 || () -> G32. }\nAusführen || () -> G32 { ergo Q/qs_i32(). }\n",
            "--backend x64"},
        {"Q || fremd »qs_gibt_es_nicht« { f || () -> G32. }\nAusführen || () -> G32 { ergo Q/f(). }\n",
            "nicht geladen"},
        {"Q || fremd »qs_fremd_vm« { qs_fehlt || () -> G32. }\nAusführen || () -> G32 { ergo Q/qs_fehlt(). }\n",
            "kein Symbol"},
    };
    for (size_t i = 0; i < sizeof(fehlerfälle) / sizeof(fehlerfälle[0]); ++i)
    {
        erg = qs_fremd_vm_lauf(&sp, bs, fehlerfälle[i].quelle, SPF_OPT_STUFE_O0, fremd, ausgabe, (g64)sizeof(ausgabe));
        TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, fehlerfälle[i].meldung), "Fehlermeldung");
    }
    spf_fremd_freigeben(fremd);

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_c.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_vm.dll"));
    bis_bs_datei_löschen(&bs, bis_text("e/libqs_fremd_vm.so"));
    qs_fremd_nebendateien_löschen(&bs);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

typedef struct QS_fremd_ct_t
{
    w32 ok;
    n64 übersprungen;
    g32 hinweise;
    g32 fehler;
    char ausgabe[256];
} QS_fremd_ct_t;

// Prüft und führt alle »#!« aus; `erlaubt` und `ziel_abweichend` steuern die Fälle
static QS_fremd_ct_t
qs_fremd_comptime(BIS_betriebssystem_t bs, const char* quelle, w32 erlaubt, w32 ziel_abweichend, const char* meldung)
{
    QS_fremd_ct_t erg = {0};
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    if (ziel_abweichend)
    {
        sch.ziel_sysv = !sch.ziel_sysv;
    }
    BIS_text_t datei = bis_text("e/qs_fremd_ct.sss");
    SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);
    SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
    sem_system_zone_init(&sp, system);
    SEM_t* sem = sem_neu(&sp, asb, system, global);
    sem_starten(&sch, sem, true);

    SPF_ausgabe_puffer_t puffer = {0};
    bis_sf_init(&puffer);
    SPF_fremd_t* fremd = erlaubt ? spf_fremd_erstellen(&sp) : NULL;
    SPF_comptime_optionen_t opt = {.ausgabe_puffer = &puffer, .fremd = fremd, .übersprungen = &erg.übersprungen};
    erg.ok = !spf_diagnostik_hat_meldungen(*sem->diagnostik) && spf_comptime_ausführen(&sp, &sch, asb, sem, opt);
    spf_fremd_freigeben(fremd);

    w32 gefunden = meldung == NULL;
    for (g32 i = 0; i < bis_feld_anzahl(sem->diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, i);
        erg.hinweise += m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_HINWEIS;
        erg.fehler += m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER;
        char text[1024];
        snprintf(text, sizeof(text), "%.*s", (int)m->fehler->text.größe, m->fehler->text.daten);
        gefunden = gefunden || strstr(text, meldung) != NULL;
        if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER && meldung == NULL)
        {
            fprintf(stderr, "\n  %s\n", text);
        }
    }
    erg.ok = erg.ok && gefunden;
    g64 n = 0;
    for (; n < (g64)bis_sf_anzahl(&puffer) && n + 1 < (g64)sizeof(erg.ausgabe); ++n)
    {
        erg.ausgabe[n] = bis_sf_wert(&puffer, n);
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
fremd_prüfer_erstellungszeit_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    const char* quelle =
        "C || fremd »c« { abs || (x | G32) -> G32. }\n"
        "Doppelt || (x | G32) -> G32 { ergo x * 2. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  a |= #! C/abs(-21).\n"
        "  b |= #! Doppelt(4).\n"
        "  annahme(a == 21 ∧ b == 8).\n"
        "  ergo 0.\n"
        "}\n";

    QS_fremd_ct_t erg = qs_fremd_comptime(bs, quelle, true, false, NULL);
    TEST_ANNAHME(erg.ok && erg.übersprungen == 0 && erg.hinweise == 0 && erg.fehler == 0, "Erlaubt: beide ausgewertet");

    erg = qs_fremd_comptime(bs, quelle, false, false, "nicht ausgewertet");
    TEST_ANNAHME(erg.ok && erg.übersprungen == 1 && erg.hinweise == 1 && erg.fehler == 0,
        "Ohne Erlaubnis: ein Hinweis, kein Fehler, das reine »#!« läuft");

    erg = qs_fremd_comptime(bs, quelle, true, true, "weicht vom Host");
    TEST_ANNAHME(!erg.ok, "Abweichendes Ziel ist ein Fehler");
    TEST_ANNAHME_GL_G32(1, erg.fehler, "Genau ein Fehler beim abweichenden Ziel");

    // Auch ein nie durchlaufener Zweig zählt, und nichts davor wird ausgeführt
    const char* zweig =
        "C || fremd »c« { abs || (x | G32) -> G32. }\n"
        "Wähle || (j | Bool) -> G32 { #ausgabe 4711 wenn j { ergo C/abs(-1). } ergo 5. }\n"
        "Ausführen || () -> G32 { ergo #! Wähle(unwahr). }\n";
    erg = qs_fremd_comptime(bs, zweig, false, false, "nicht ausgewertet");
    TEST_ANNAHME(erg.übersprungen == 1 && strstr(erg.ausgabe, "4711") == NULL, "Nicht teilweise ausführen");

    // Ein Anfangswert mit fremdem Aufruf betrifft nur ein »#!«, das ihn braucht
    const char* global_init =
        "C || fremd »c« { abs || (x | G32) -> G32. }\n"
        "g | G32 = C/abs(-3).\n"
        "Ausführen || () -> G32 { x |= #! 1 + 1. ergo #! g + 1. }\n";
    erg = qs_fremd_comptime(bs, global_init, false, false, "nicht ausgewertet");
    TEST_ANNAHME(erg.übersprungen == 1 && erg.hinweise == 1, "Nur das »#!« mit »g« bleibt unausgewertet");

    return prüfung_ergebnis_erfolg();
}

// Führt eine REPL-Zeile aus und liefert, ob sie gelang; `ausgabe` erhält ihre Ausgabe
static w32
qs_fremd_repl_zeile(BIS_speicher_t* sp, SPF_repl_t* repl, const char* zeile, char* ausgabe, g64 ausgabe_größe)
{
    SPF_ausgabe_puffer_t puffer = {0};
    bis_sf_init(&puffer);
    SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)zeile), NULL, &puffer);
    (void)sp;
    g64 n = 0;
    for (; n < (g64)bis_sf_anzahl(&puffer) && n + 1 < ausgabe_größe; ++n)
    {
        ausgabe[n] = bis_sf_wert(&puffer, n);
    }
    ausgabe[n] = '\0';
    return erg.erfolgreich;
}

Prüfung_Ergebnis
fremd_prüfer_repl_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t flüchtig = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    char aus[512];
    const char* block = "C || fremd »c« { abs || (x | G32) -> G32. }";

    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &flüchtig, bs, repl);
    repl->fremd = spf_fremd_erstellen(&sp);
    TEST_ANNAHME(qs_fremd_repl_zeile(&sp, repl, block, aus, (g64)sizeof(aus)), "Block deklarieren");
    TEST_ANNAHME(qs_fremd_repl_zeile(&sp, repl, "C/abs(-41) + 1", aus, (g64)sizeof(aus)) && strstr(aus, "42") != NULL,
        "Erster Aufruf");
    TEST_ANNAHME(qs_fremd_repl_zeile(&sp, repl, "#! C/abs(-7)", aus, (g64)sizeof(aus)) && strstr(aus, "7") != NULL,
        "Aufruf in »#!«");
    TEST_ANNAHME(qs_fremd_repl_zeile(&sp, repl, "C/abs(-13)", aus, (g64)sizeof(aus)) && strstr(aus, "13") != NULL,
        "Weiterer Aufruf nach dem Zurücksetzen des Zeilenspeichers");

    // Halde und Fäden arbeiten auf Variablen aus früheren Zeilen
    static const struct { const char* zeile; const char* erwartet; } folge[] = {
        { "#import »std/sammlung/liste.sss«", "" },
        { "l |= Liste[G32]/Neu()", "" },
        { "l/Anhängen(3)", "" },
        { "l/Anhängen(4)", "" },
        { "l/länge", "2" },
        { "l[0] + l[1]", "7" },
        { "x | G32 = 10", "" },
        { "P || #import »std/parallel.sss«", "" },
        { "Tu || (w | *G32) { *w = *w * 2. }", "" },
        { "Tut || () -> G32 { f; e |= P/Starten(Tu; &x). P/Warten(&f). ergo x. }", "" },
        { "Tut()", "20" },
        { "Tut()", "40" },
        { "l[1] + x", "44" },
    };
    for (size_t i = 0; i < sizeof(folge) / sizeof(folge[0]); ++i)
    {
        w32 ging = qs_fremd_repl_zeile(&sp, repl, folge[i].zeile, aus, (g64)sizeof(aus));
        TEST_ANNAHME(ging && strstr(aus, folge[i].erwartet) != NULL, (char*)folge[i].zeile);
    }
    spf_repl_freigeben(repl);
    spf_fremd_freigeben(repl->fremd);

    // Ohne Erlaubnis (Standard der Bibliothek) läuft nichts Fremdes
    spf_repl_init(&sp, &flüchtig, bs, repl);
    TEST_ANNAHME(qs_fremd_repl_zeile(&sp, repl, block, aus, (g64)sizeof(aus)), "Deklarieren geht immer");
    TEST_ANNAHME(!qs_fremd_repl_zeile(&sp, repl, "C/abs(-1)", aus, (g64)sizeof(aus)), "Aufruf ohne Erlaubnis");
    TEST_ANNAHME(!qs_fremd_repl_zeile(&sp, repl, "#! C/abs(-1)", aus, (g64)sizeof(aus)), "»#!« ohne Erlaubnis");

    spf_repl_freigeben(repl);
    bis_speicher_arena_zerstören(&flüchtig);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Export-Laufzeit (k/ffi.md 5.6, sss-uaw.4.2): C-Bibliothek, die sss_rt_export_betreten direkt prüft
static const char qs_export_bib_c_quelle[] =
    "#if !defined(_WIN32) && !defined(WIN32)\n"
    "#define _DEFAULT_SOURCE\n"
    "#include <unistd.h>\n"
    "#define QS_EXP\n"
    "#else\n"
    "#include <windows.h>\n"
    "#define QS_EXP __declspec(dllexport)\n"
    "#endif\n"
    "#include <stdint.h>\n"
    "#include <string.h>\n"
    "typedef struct sss_rt_modul_t {\n"
    "  int64_t umgebung_groesse;\n"
    "  const char* const* texte_daten;\n"
    "  const int64_t* texte_laengen;\n"
    "  int64_t texte_anzahl;\n"
    "  void (*init_routine)(void* umgebung);\n"
    "} sss_rt_modul_t;\n"
    "extern void* sss_rt_export_betreten(const sss_rt_modul_t* modul);\n"
    "extern void* sss_rt_alloka(int64_t groesse);\n"
    "extern int64_t sss_rt_marke_laden(void);\n"
    "extern void sss_rt_marke_setzen(int64_t marke);\n"
    "extern void sss_rt_umgebung_merken(void* umgebung);\n"
    "extern void* sss_rt_callback_betreten(void);\n"
    "extern int64_t sss_rt_fremdf\xC3\xA4""den_aktiv(void);\n"
    "void sss_faden_schale(void* r, void* d, void* u) { (void)r; (void)d; (void)u; }\n"
    "static const char* const qs_texte[] = { \"Hallo\" };\n"
    "static const int64_t qs_laengen[] = { 5 };\n"
    "static int64_t qs_init_anzahl = 0;\n"
    "static int64_t qs_global_wert = 0;\n"
    "static int qs_reentrant_ok = 0;\n"
    "static void qs_init(void* umg);\n"
    "static const sss_rt_modul_t qs_modul = { 64, qs_texte, qs_laengen, 1, qs_init };\n"
    "static void qs_init(void* umg) {\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  InterlockedIncrement64(&qs_init_anzahl);\n"
    "  Sleep(15);\n"
    "#else\n"
    "  __atomic_add_fetch(&qs_init_anzahl, 1, __ATOMIC_SEQ_CST);\n"
    "  usleep(15000);\n"
    "#endif\n"
    "  uint8_t* u = (uint8_t*)umg;\n"
    "  int64_t temp_spur = 0xCAFE;\n"
    "  int64_t standard = 7777;\n"
    "  memcpy(u + 24, &temp_spur, 8);\n"
    "  memcpy(u + 40, &standard, 8);\n"
    "  void* erneut = sss_rt_export_betreten(&qs_modul);\n"
    "  if (erneut == umg) qs_reentrant_ok = 1;\n"
    "  qs_global_wert = 123456;\n"
    "}\n"
    "typedef struct qs_erg_t {\n"
    "  int64_t global_wert;\n"
    "  uint32_t faden_index;\n"
    "  int64_t temp_wert;\n"
    "  int64_t umg_wert;\n"
    "  int arena_ok;\n"
    "  int cb_ok;\n"
    "  int idempotent_ok;\n"
    "} qs_erg_t;\n"
    "QS_EXP void qs_export_lesen(qs_erg_t* aus) {\n"
    "  void* umg = sss_rt_export_betreten(&qs_modul);\n"
    "  void* umg2 = sss_rt_export_betreten(&qs_modul);\n"
    "  int64_t marke = sss_rt_marke_laden();\n"
    "  int64_t* block = (int64_t*)sss_rt_alloka(64);\n"
    "  block[0] = 4242; block[7] = 9999;\n"
    "  int arena_ok = (block[0] == 4242 && block[7] == 9999 && sss_rt_marke_laden() > marke);\n"
    "  sss_rt_marke_setzen(marke);\n"
    "  arena_ok = arena_ok && (sss_rt_marke_laden() == marke);\n"
    "  sss_rt_umgebung_merken(umg);\n"
    "  void* cb_umg = sss_rt_callback_betreten();\n"
    "  uint8_t* u = (uint8_t*)umg;\n"
    "  uint32_t idx = 0; int64_t temp = 0; int64_t wert = 0;\n"
    "  memcpy(&idx, u, 4); memcpy(&temp, u + 24, 8); memcpy(&wert, u + 40, 8);\n"
    "  aus->global_wert = qs_global_wert;\n"
    "  aus->faden_index = idx;\n"
    "  aus->temp_wert = temp;\n"
    "  aus->umg_wert = wert;\n"
    "  aus->arena_ok = arena_ok;\n"
    "  aus->cb_ok = (cb_umg == umg);\n"
    "  aus->idempotent_ok = (umg2 == umg);\n"
    "}\n"
    "QS_EXP int64_t qs_export_init_anzahl(void) { return qs_init_anzahl; }\n"
    "QS_EXP int qs_export_reentrant_ok(void) { return qs_reentrant_ok; }\n"
    "QS_EXP int64_t qs_export_aktive_faeden(void) { return sss_rt_fremdf\xC3\xA4""den_aktiv(); }\n";

static const char qs_export_treiber_c_quelle[] =
    "#if defined(_WIN32) || defined(WIN32)\n"
    "#include <windows.h>\n"
    "#include <process.h>\n"
    "#else\n"
    "#define _DEFAULT_SOURCE\n"
    "#include <dlfcn.h>\n"
    "#include <pthread.h>\n"
    "#endif\n"
    "#include <stdint.h>\n"
    "#include <stdio.h>\n"
    "#include <stdlib.h>\n"
    "typedef struct qs_erg_t {\n"
    "  int64_t global_wert;\n"
    "  uint32_t faden_index;\n"
    "  int64_t temp_wert;\n"
    "  int64_t umg_wert;\n"
    "  int arena_ok;\n"
    "  int cb_ok;\n"
    "  int idempotent_ok;\n"
    "} qs_erg_t;\n"
    "typedef void (*fn_lesen_t)(qs_erg_t*);\n"
    "typedef int64_t (*fn_i64_t)(void);\n"
    "typedef int (*fn_int_t)(void);\n"
    "static fn_lesen_t p_lesen = NULL;\n"
    "static volatile long start_frei = 0;\n"
    "static qs_erg_t ergebnisse[8];\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static unsigned __stdcall arbeiter(void* arg) {\n"
    "  int k = *(int*)arg;\n"
    "  while (InterlockedCompareExchange(&start_frei, 0, 0) == 0) { SwitchToThread(); }\n"
    "  p_lesen(&ergebnisse[k]);\n"
    "  return 0;\n"
    "}\n"
    "#else\n"
    "static void* arbeiter(void* arg) {\n"
    "  int k = *(int*)arg;\n"
    "  while (__atomic_load_n(&start_frei, __ATOMIC_ACQUIRE) == 0) { }\n"
    "  p_lesen(&ergebnisse[k]);\n"
    "  return NULL;\n"
    "}\n"
    "#endif\n"
    "static int welle_laufen(int n) {\n"
    "  int ids[8];\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  HANDLE h[8];\n"
    "  InterlockedExchange(&start_frei, 0);\n"
    "  for (int i = 0; i < n; ++i) {\n"
    "    ids[i] = i;\n"
    "    h[i] = (HANDLE)_beginthreadex(NULL, 0, arbeiter, &ids[i], 0, NULL);\n"
    "    if (!h[i]) return 10;\n"
    "  }\n"
    "  InterlockedExchange(&start_frei, 1);\n"
    "  for (int i = 0; i < n; ++i) { WaitForSingleObject(h[i], INFINITE); CloseHandle(h[i]); }\n"
    "#else\n"
    "  pthread_t t[8];\n"
    "  __atomic_store_n(&start_frei, 0, __ATOMIC_RELEASE);\n"
    "  for (int i = 0; i < n; ++i) {\n"
    "    ids[i] = i;\n"
    "    if (pthread_create(&t[i], NULL, arbeiter, &ids[i]) != 0) return 10;\n"
    "  }\n"
    "  __atomic_store_n(&start_frei, 1, __ATOMIC_RELEASE);\n"
    "  for (int i = 0; i < n; ++i) pthread_join(t[i], NULL);\n"
    "#endif\n"
    "  return 0;\n"
    "}\n"
    "int main(int argc, char** argv) {\n"
    "  if (argc < 2) return 1;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  HMODULE bib = LoadLibraryA(argv[1]);\n"
    "  if (!bib) { fprintf(stderr, \"LoadLibrary fehlgeschlagen\\n\"); return 2; }\n"
    "  p_lesen = (fn_lesen_t)GetProcAddress(bib, \"qs_export_lesen\");\n"
    "  fn_i64_t p_init = (fn_i64_t)GetProcAddress(bib, \"qs_export_init_anzahl\");\n"
    "  fn_int_t p_re = (fn_int_t)GetProcAddress(bib, \"qs_export_reentrant_ok\");\n"
    "  fn_i64_t p_aktiv = (fn_i64_t)GetProcAddress(bib, \"qs_export_aktive_faeden\");\n"
    "#else\n"
    "  void* bib = dlopen(argv[1], RTLD_NOW);\n"
    "  if (!bib) { fprintf(stderr, \"dlopen: %s\\n\", dlerror()); return 2; }\n"
    "  p_lesen = (fn_lesen_t)dlsym(bib, \"qs_export_lesen\");\n"
    "  fn_i64_t p_init = (fn_i64_t)dlsym(bib, \"qs_export_init_anzahl\");\n"
    "  fn_int_t p_re = (fn_int_t)dlsym(bib, \"qs_export_reentrant_ok\");\n"
    "  fn_i64_t p_aktiv = (fn_i64_t)dlsym(bib, \"qs_export_aktive_faeden\");\n"
    "#endif\n"
    "  if (!p_lesen || !p_init || !p_re || !p_aktiv) return 3;\n"
    "  if (welle_laufen(8) != 0) return 4;\n"
    "  if (p_init() != 1) { fprintf(stderr, \"init=%lld\\n\", (long long)p_init()); return 5; }\n"
    "  if (p_re() != 1) { fprintf(stderr, \"reentrant=0\\n\"); return 6; }\n"
    "  int null_anzahl = 0;\n"
    "  for (int i = 0; i < 8; ++i) {\n"
    "    qs_erg_t* e = &ergebnisse[i];\n"
    "    if (e->global_wert != 123456 || e->umg_wert != 7777 || !e->arena_ok || !e->cb_ok || !e->idempotent_ok) return 7;\n"
    "    if (e->faden_index == 0) { null_anzahl++; } else if (e->temp_wert != 0xCAFE) return 8;  /* wie beim Programmstart */\n"
    "    for (int j = i + 1; j < 8; ++j) if (e->faden_index == ergebnisse[j].faden_index) return 9;\n"
    "  }\n"
    "  if (null_anzahl != 1) return 11;\n"
    "  if (p_aktiv() != 0) { fprintf(stderr, \"aktiv nach welle 1=%lld\\n\", (long long)p_aktiv()); return 12; }\n"
    "  if (welle_laufen(4) != 0) return 13;\n"
    "  if (p_init() != 1) return 14;\n"
    "  if (p_aktiv() != 0) { fprintf(stderr, \"aktiv nach welle 2=%lld\\n\", (long long)p_aktiv()); return 15; }\n"
    "  qs_erg_t haupt = {0};\n"
    "  p_lesen(&haupt);\n"
    "  if (haupt.global_wert != 123456 || haupt.umg_wert != 7777 || haupt.temp_wert != 0xCAFE || !haupt.arena_ok) return 16;\n"
    "  if (p_aktiv() != 1) { fprintf(stderr, \"aktiv haupt=%lld\\n\", (long long)p_aktiv()); return 17; }\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  FreeLibrary(bib);\n"
    "#else\n"
    "  dlclose(bib);\n"
    "#endif\n"
    "  puts(\"EXPORT_DLL_OK\");\n"
    "  return 0;\n"
    "}\n";

// Statische Verknüpfung (ohne DllMain) + sss_rt_modul_bereit (Mischfall mit sss_rt_init)
static const char qs_export_statisch_c_quelle[] =
    "#if defined(_WIN32) || defined(WIN32)\n"
    "#include <windows.h>\n"
    "#include <process.h>\n"
    "#else\n"
    "#define _DEFAULT_SOURCE\n"
    "#include <pthread.h>\n"
    "#endif\n"
    "#include <stdint.h>\n"
    "#include <stdio.h>\n"
    "#include <string.h>\n"
    "typedef struct sss_rt_modul_t {\n"
    "  int64_t umgebung_groesse;\n"
    "  const char* const* texte_daten;\n"
    "  const int64_t* texte_laengen;\n"
    "  int64_t texte_anzahl;\n"
    "  void (*init_routine)(void* umgebung);\n"
    "} sss_rt_modul_t;\n"
    "extern void sss_rt_init(int64_t ug, const char* const* td, const int64_t* tl, int64_t ta);\n"
    "extern void sss_rt_faden_vorbereiten(int64_t ug);\n"
    "extern void* sss_rt_umgebung_laden(void);\n"
    "extern void sss_rt_modul_bereit(void);\n"
    "extern void* sss_rt_export_betreten(const sss_rt_modul_t* modul);\n"
    "extern void* sss_rt_alloka(int64_t groesse);\n"
    "extern int64_t sss_rt_fremdf\xC3\xA4""den_aktiv(void);\n"
    "void sss_faden_schale(void* r, void* d, void* u) { (void)r; (void)d; (void)u; }\n"
    "static int64_t init_aufrufe = 0;\n"
    "static void init_fn(void* umg) {\n"
    "  init_aufrufe += 1;\n"
    "  int64_t w = 5555;\n"
    "  memcpy((uint8_t*)umg + 40, &w, 8);\n"
    "}\n"
    "static const sss_rt_modul_t modul = { 64, NULL, NULL, 0, init_fn };\n"
    "static int64_t g_werte[4];\n"
    "static uint32_t g_indizes[4];\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static unsigned __stdcall lauf(void* arg) {\n"
    "  int k = *(int*)arg;\n"
    "  void* umg = sss_rt_export_betreten(&modul);\n"
    "  int64_t* p = (int64_t*)sss_rt_alloka(32); *p = k;\n"
    "  memcpy(&g_indizes[k], (uint8_t*)umg, 4);\n"
    "  memcpy(&g_werte[k], (uint8_t*)umg + 40, 8);\n"
    "  return 0;\n"
    "}\n"
    "#else\n"
    "static void* lauf(void* arg) {\n"
    "  int k = *(int*)arg;\n"
    "  void* umg = sss_rt_export_betreten(&modul);\n"
    "  int64_t* p = (int64_t*)sss_rt_alloka(32); *p = k;\n"
    "  memcpy(&g_indizes[k], (uint8_t*)umg, 4);\n"
    "  memcpy(&g_werte[k], (uint8_t*)umg + 40, 8);\n"
    "  return NULL;\n"
    "}\n"
    "#endif\n"
    "int main(int argc, char** argv) {\n"
    "  int modus_bereit = (argc > 1 && argv[1][0] == 'b');\n"
    "  if (modus_bereit) {\n"
    "    sss_rt_init(64, NULL, NULL, 0);\n"
    "    sss_rt_faden_vorbereiten(64);\n"
    "    int64_t w = 8888;\n"
    "    memcpy((uint8_t*)sss_rt_umgebung_laden() + 40, &w, 8);\n"
    "    sss_rt_modul_bereit();\n"
    "  }\n"
    "  int ids[4];\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  HANDLE h[4];\n"
    "  for (int i = 0; i < 4; ++i) {\n"
    "    ids[i] = i;\n"
    "    h[i] = (HANDLE)_beginthreadex(NULL, 0, lauf, &ids[i], 0, NULL);\n"
    "    if (!h[i]) return 2;\n"
    "  }\n"
    "  for (int i = 0; i < 4; ++i) { WaitForSingleObject(h[i], INFINITE); CloseHandle(h[i]); }\n"
    "#else\n"
    "  pthread_t t[4];\n"
    "  for (int i = 0; i < 4; ++i) {\n"
    "    ids[i] = i;\n"
    "    if (pthread_create(&t[i], NULL, lauf, &ids[i]) != 0) return 2;\n"
    "  }\n"
    "  for (int i = 0; i < 4; ++i) pthread_join(t[i], NULL);\n"
    "#endif\n"
    "  if (sss_rt_fremdf\xC3\xA4""den_aktiv() != 0) { fprintf(stderr, \"aktiv=%lld\\n\", (long long)sss_rt_fremdf\xC3\xA4""den_aktiv()); return 3; }\n"
    "  int64_t erwartet = modus_bereit ? 8888 : 5555;\n"
    "  if (init_aufrufe != (modus_bereit ? 0 : 1)) { fprintf(stderr, \"init=%lld\\n\", (long long)init_aufrufe); return 4; }\n"
    "  for (int i = 0; i < 4; ++i) {\n"
    "    if (g_werte[i] != erwartet) return 5;\n"
    "    if (modus_bereit && g_indizes[i] == 0) return 6;\n"
    "    for (int j = i + 1; j < 4; ++j) if (g_indizes[i] == g_indizes[j]) return 7;\n"
    "  }\n"
    "  puts(\"EXPORT_STATISCH_OK\");\n"
    "  return 0;\n"
    "}\n";

Prüfung_Ergebnis
fremd_prüfer_export_laufzeit_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t bib_txt = {.daten = (char*)qs_export_bib_c_quelle, .größe = (g32)strlen(qs_export_bib_c_quelle)};
    BIS_text_t tr_txt = {.daten = (char*)qs_export_treiber_c_quelle, .größe = (g32)strlen(qs_export_treiber_c_quelle)};
    BIS_text_t st_txt = {.daten = (char*)qs_export_statisch_c_quelle, .größe = (g32)strlen(qs_export_statisch_c_quelle)};
    BIS_text_t emb_txt = {.daten = (char*)sss_rt_eingebettet, .größe = (g32)(sizeof(sss_rt_eingebettet) - 1)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_export_bib.c"), bib_txt), "Export-Bib-Quelle schreiben");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_export_treiber.c"), tr_txt), "Export-Treiber-Quelle schreiben");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_export_statisch.c"), st_txt), "Export-Statisch-Quelle schreiben");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_export_rt_eingebettet.c"), emb_txt), "Eingebettete Laufzeit schreiben");

    g32 code = -1;
    char meldungen[4096] = {0};

#if defined(_WIN32) || defined(WIN32)
    const char* treiber_exe = "e/qs_export_treiber.exe";
    const char* statisch_exe = "e/qs_export_statisch.exe";
    const char* bib_pfad = "e/qs_export_rt.dll";
    const char* tr_args[] = {
        "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-D_CRT_SECURE_NO_WARNINGS",
        "-Wall", "-Wextra", "-Werror", "e/qs_export_treiber.c", "-o", treiber_exe
    };
    g32 tr_n = 11;
#else
    const char* treiber_exe = "e/qs_export_treiber";
    const char* statisch_exe = "e/qs_export_statisch";
    const char* bib_pfad = "./e/libqs_export_rt.so";
    const char* tr_args[] = {
        "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-pthread",
        "-Wall", "-Wextra", "-Werror", "e/qs_export_treiber.c", "-ldl", "-o", treiber_exe
    };
    g32 tr_n = 12;
#endif
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, tr_args, tr_n, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Export-Treiber übersetzen");

    const char* laufzeiten[2] = { "q/rt/sss_rt.c", "e/qs_export_rt_eingebettet.c" };
    for (g32 i = 0; i < 2; ++i)
    {
        // 1. Dynamische Bibliothek (DLL/.so mit DllMain bzw. pthread_key-Destruktor)
        meldungen[0] = '\0';
        code = -1;
#if defined(_WIN32) || defined(WIN32)
        const char* dll_args[] = {
            "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-D_CRT_SECURE_NO_WARNINGS",
            "-DSSS_RT_BIBLIOTHEK", "-Wall", "-Wextra", "-Werror", "-shared",
            "e/qs_export_bib.c", laufzeiten[i], "-o", bib_pfad
        };
        g32 dll_n = 14;
#else
        const char* dll_args[] = {
            "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-pthread",
            "-DSSS_RT_BIBLIOTHEK", "-Wall", "-Wextra", "-Werror", "-shared", "-fPIC",
            "e/qs_export_bib.c", laufzeiten[i], "-lm", "-o", "e/libqs_export_rt.so"
        };
        g32 dll_n = 16;
#endif
        w32 ok_dll = bis_bs_prozess_ausführen(&bs, dll_args, dll_n, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0;
        if (!ok_dll) fprintf(stderr, "DLL-Bau (%s): %s\n", laufzeiten[i], meldungen);
        TEST_ANNAHME(ok_dll, "Export-Laufzeit als gemeinsame Bibliothek übersetzen");

        meldungen[0] = '\0';
        code = -1;
        const char* lauf_args[] = { treiber_exe, bib_pfad };
        w32 ok_lauf = bis_bs_prozess_ausführen(&bs, lauf_args, 2, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0;
        if (!ok_lauf) fprintf(stderr, "DLL-Lauf (%s, code=%d): %s\n", laufzeiten[i], code, meldungen);
        TEST_ANNAHME(ok_lauf && strstr(meldungen, "EXPORT_DLL_OK") != NULL,
            "Export-Laufzeit (DLL/.so): einmaliges __init, lazy Fäden und Aufräumhook");

        // 2. Statische Verknüpfung (ohne DllMain) + sss_rt_modul_bereit
        meldungen[0] = '\0';
        code = -1;
#if defined(_WIN32) || defined(WIN32)
        const char* st_args[] = {
            "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-D_CRT_SECURE_NO_WARNINGS",
            "-DSSS_RT_BIBLIOTHEK", "-DSSS_RT_OHNE_DLLMAIN", "-Wall", "-Wextra", "-Werror",
            "e/qs_export_statisch.c", laufzeiten[i], "-o", statisch_exe
        };
        g32 st_n = 14;
#else
        const char* st_args[] = {
            "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-pthread",
            "-DSSS_RT_BIBLIOTHEK", "-DSSS_RT_OHNE_DLLMAIN", "-Wall", "-Wextra", "-Werror",
            "e/qs_export_statisch.c", laufzeiten[i], "-lm", "-o", statisch_exe
        };
        g32 st_n = 15;
#endif
        w32 ok_st = bis_bs_prozess_ausführen(&bs, st_args, st_n, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0;
        if (!ok_st) fprintf(stderr, "Statisch-Bau (%s): %s\n", laufzeiten[i], meldungen);
        TEST_ANNAHME(ok_st, "Export-Laufzeit statisch übersetzen");

        const char* modi[2] = { "a", "b" };
        for (g32 m = 0; m < 2; ++m)
        {
            meldungen[0] = '\0';
            code = -1;
            const char* st_lauf_args[] = { statisch_exe, modi[m] };
            w32 ok_st_lauf = bis_bs_prozess_ausführen(&bs, st_lauf_args, 2, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0;
            if (!ok_st_lauf) fprintf(stderr, "Statisch-Lauf (%s, modus=%s, code=%d): %s\n", laufzeiten[i], modi[m], code, meldungen);
            TEST_ANNAHME(ok_st_lauf && strstr(meldungen, "EXPORT_STATISCH_OK") != NULL,
                "Export-Laufzeit statisch (FLS/Key-Destruktor & sss_rt_modul_bereit)");
        }
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_bib.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_treiber.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_statisch.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_rt_eingebettet.c"));
    bis_bs_datei_löschen(&bs, bis_text((char*)treiber_exe));
    bis_bs_datei_löschen(&bs, bis_text((char*)statisch_exe));
#if defined(_WIN32) || defined(WIN32)
    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_rt.dll"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_rt.lib"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_rt.exp"));
#else
    bis_bs_datei_löschen(&bs, bis_text("e/libqs_export_rt.so"));
#endif
    return prüfung_ergebnis_erfolg();
}

// End-to-End-Prüfung für Export als C-Bibliothek (k/ffi.md 5.6, sss-uaw.4.3):
// Programm ohne Ausführen, verschiedene C-Typen, __init, #umgebung, fremd, zweiter C-Faden, Panik
static const char qs_export_sss_bib[] =
    "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
    "C || fremd »c« { abs || (x | G32) -> G32. }\n"
    "Punkt || schablone { x | D64. y | D64. }\n"
    "Status || variante(G32) { Gut = 0. Leer = 7. }\n"
    "basis | G32 = 90.\n"
    "basis += 10.\n" // Anweisung auf Dateiebene: läuft beim ersten Export-Aufruf (sss-aaxh)
    "#umgebung faktor | G32 = 3.\n"
    "Verdoppeln || (x | G32) -> G32 { ergo x * 2. }\n"
    "Addiere || (a | G32; b | G32) -> G32 #export »addiere«\n"
    "{\n"
    "  ergo Verdoppeln(a + b) * umgebung/faktor + basis.\n"
    "}\n"
    "Schmal || (a | G8; b | N8; c | G16; d | N16) -> G64 #export\n"
    "{\n"
    "  x | G64 = a. y | G64 = b. z | G64 = c. w | G64 = d.\n"
    "  ergo x + y + z + w.\n"
    "}\n"
    "Gleit || (a | D32; b | D32) -> D32 #export »gleit«\n"
    "{\n"
    "  ergo a + b.\n"
    "}\n"
    "Skaliere || (p | *Punkt; f | D64) #export »punkt_skalieren«\n"
    "{\n"
    "  p/x = p/x * f.\n"
    "  p/y = p/y * f.\n"
    "}\n"
    "Vielleicht || (p | Option[*G32]) -> G32 #export »vielleicht«\n"
    "{\n"
    "  weiche p { /Etwas(z) => { ergo *z + 1. } /Nichts => { ergo -1. } }\n"
    "}\n"
    "Spiegel || (p | Option[*G32]) -> Option[*G32] #export »spiegel«\n"
    "{\n"
    "  weiche p { /Etwas(z) => { ergo /Etwas(z). } /Nichts => { ergo /Nichts. } }\n"
    "}\n"
    "PrüfeStatus || (x | G32) -> Status #export »status«\n"
    "{\n"
    "  wenn x == 0 { ergo Status/Leer. }\n"
    "  ergo Status/Gut.\n"
    "}\n"
    "FadenNummer || () -> N32 #export »faden_nummer«\n"
    "{\n"
    "  ergo umgebung/thread_index.\n"
    "}\n"
    "TextLang || () -> N64 #export »text_lang«\n"
    "{\n"
    "  t |= \"Hallo Welt\".\n"
    "  ergo t/länge.\n"
    "}\n"
    "CAbs || (x | G32) -> G32 #export »c_abs«\n"
    "{\n"
    "  ergo C/abs(x).\n"
    "}\n"
    // Elf Kommazahlen leben zugleich: mehr, als in die flüchtigen XMM-Register passen (sss-b1t1)
    "VieleKommazahlen || (a | D64; b | D64; c | D64; n | G32) -> D64 #export »viele_kommazahlen«\n"
    "{\n"
    "  s | D64 = 0,0. t | D64 = 1,0. u | D64 = 2,0. v | D64 = 3,0.\n"
    "  w | D64 = 4,0. x | D64 = 5,0. y | D64 = 6,0. z | D64 = 7,0.\n"
    "  für i | 0..n\n"
    "  {\n"
    "    s = s + a * t. t = t + b * u. u = u - c * v. v = v + a * w.\n"
    "    w = w - b * x. x = x + c * y. y = y - a * z. z = z + b * s.\n"
    "  }\n"
    "  ergo s + t + u + v + w + x + y + z.\n"
    "}\n"
    // Mehr Parameter als Argumentregister (sss-66a8)
    "VieleArgumente || (a | G8; b | D32; p | Option[*G32]; c | N16; d | D64; e | G32; f | G64; g | D32; r | Option[*G32];\n"
    "  h | G8; i | D64; j | D32; k | D64; l | D64; m | D64; n | D64; o | D64) -> D64 #export »viele_argumente«\n"
    "{\n"
    "  annahme(a == -1 ∧ c == 60000 ∧ e == -70000 ∧ f == 1099511627776 ∧ h == -9).\n"
    "  annahme(b == 1,5 ∧ d == 2,25 ∧ g == 0,5 ∧ i == 4,0 ∧ j == 5,5 ∧ k == 6,0 ∧ l == 7,0 ∧ m == 8,0).\n"
    "  erg | D64 = n * 100,0 + o.\n"
    "  weiche p { /Etwas(z) => { erg += *z * 1000. } /Nichts => { } }\n"
    "  weiche r { /Etwas(z) => { erg += *z * 100000. } /Nichts => { } }\n"
    "  ergo erg.\n"
    "}\n"
    "Sprengen || () #export »sprengen«\n"
    "{\n"
    "  annahme(unwahr).\n"
    "}\n";

static const char qs_export_c_nutzer[] =
    "#if defined(_WIN32) || defined(WIN32)\n"
    "#include <windows.h>\n"
    "#include <process.h>\n"
    "#else\n"
    "#define _DEFAULT_SOURCE\n"
    "#include <pthread.h>\n"
    "#endif\n"
    "#include <stdint.h>\n"
    "#include <stdio.h>\n"
    "#include <string.h>\n"
    "struct Punkt { double x; double y; };\n"
    "extern int32_t addiere(int32_t a, int32_t b);\n"
    "extern int64_t Schmal(int8_t a, uint8_t b, int16_t c, uint16_t d);\n"
    "extern float gleit(float a, float b);\n"
    "extern void punkt_skalieren(struct Punkt* p, double f);\n"
    "extern int32_t vielleicht(const int32_t* p);\n"
    "extern const int32_t* spiegel(const int32_t* p);\n"
    "extern int32_t status(int32_t x);\n"
    "extern uint32_t faden_nummer(void);\n"
    "extern int64_t text_lang(void);\n"
    "extern int32_t c_abs(int32_t x);\n"
    "extern void sprengen(void);\n"
    "extern double viele_kommazahlen(double a, double b, double c, int32_t n);\n"
    "extern double viele_argumente(int8_t a, float b, int32_t* p, uint16_t c, double d, int32_t e, int64_t f, float g, int32_t* r,\n"
    "  int8_t h, double i, float j, double k, double l, double m, double n, double o);\n"
    // Win64: XMM6 bis XMM15 müssen einen Aufruf mit allen 16 Byte überstehen
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static int xmm_verfaelscht(void) {\n"
    "  uint64_t soll[20], ist[20];\n"
    "  for (int i = 0; i < 20; ++i) soll[i] = 0x1122334455667788ull * (uint64_t)(i + 1);\n"
    "  double halb = 0.5;\n"
    "  __asm__ volatile(\n"
    "    \"movups (%0), %%xmm6\\n movups 16(%0), %%xmm7\\n movups 32(%0), %%xmm8\\n movups 48(%0), %%xmm9\\n\"\n"
    "    \"movups 64(%0), %%xmm10\\n movups 80(%0), %%xmm11\\n movups 96(%0), %%xmm12\\n\"\n"
    "    \"movups 112(%0), %%xmm13\\n movups 128(%0), %%xmm14\\n movups 144(%0), %%xmm15\\n\"\n"
    "    \"movsd (%2), %%xmm0\\n movsd (%2), %%xmm1\\n movsd (%2), %%xmm2\\n movl $3, %%r9d\\n\"\n"
    // Clang sieht den Aufruf nicht und richtet den Stapel dafür nicht aus
    "    \"movq %%rsp, %%r12\\n andq $-16, %%rsp\\n subq $32, %%rsp\\n callq *%3\\n movq %%r12, %%rsp\\n\"\n"
    "    \"movups %%xmm6, (%1)\\n movups %%xmm7, 16(%1)\\n movups %%xmm8, 32(%1)\\n movups %%xmm9, 48(%1)\\n\"\n"
    "    \"movups %%xmm10, 64(%1)\\n movups %%xmm11, 80(%1)\\n movups %%xmm12, 96(%1)\\n\"\n"
    "    \"movups %%xmm13, 112(%1)\\n movups %%xmm14, 128(%1)\\n movups %%xmm15, 144(%1)\\n\"\n"
    "    : : \"b\"(soll), \"S\"(ist), \"D\"(&halb), \"r\"(viele_kommazahlen)\n"
    "    : \"rax\", \"rcx\", \"rdx\", \"r8\", \"r9\", \"r10\", \"r11\", \"r12\", \"xmm0\", \"xmm1\", \"xmm2\", \"xmm3\", \"xmm4\",\n"
    "      \"xmm5\", \"xmm6\", \"xmm7\", \"xmm8\", \"xmm9\", \"xmm10\", \"xmm11\", \"xmm12\", \"xmm13\", \"xmm14\",\n"
    "      \"xmm15\", \"memory\", \"cc\");\n"
    "  return memcmp(soll, ist, sizeof(soll)) != 0;\n"
    "}\n"
    "#else\n"
    "static int xmm_verfaelscht(void) { return 0; }\n"
    "#endif\n"
    "static int32_t faden_erg = 0;\n"
    "static uint32_t faden_idx = 0;\n"
    "static int64_t faden_text = 0;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static unsigned __stdcall arbeiter(void* arg) {\n"
    "  (void)arg;\n"
    "  faden_erg = addiere(3, 4);\n"
    "  faden_idx = faden_nummer();\n"
    "  faden_text = text_lang();\n"
    "  return 0;\n"
    "}\n"
    "#else\n"
    "static void* arbeiter(void* arg) {\n"
    "  (void)arg;\n"
    "  faden_erg = addiere(3, 4);\n"
    "  faden_idx = faden_nummer();\n"
    "  faden_text = text_lang();\n"
    "  return NULL;\n"
    "}\n"
    "#endif\n"
    "int main(int argc, char** argv) {\n"
    "  if (argc > 1 && strcmp(argv[1], \"panik\") == 0) { sprengen(); return 0; }\n"
    "  if (addiere(2, 5) != 142) return 1;\n"
    "  if (Schmal(-5, 250, -300, 60000) != 59945) return 2;\n"
    "  if (gleit(1.5f, 2.25f) != 3.75f) return 3;\n"
    "  struct Punkt p = { 2.0, -3.5 };\n"
    "  punkt_skalieren(&p, 4.0);\n"
    "  if (p.x != 8.0 || p.y != -14.0) return 4;\n"
    "  int32_t wert = 41;\n"
    "  if (vielleicht(&wert) != 42 || vielleicht(NULL) != -1) return 5;\n"
    "  if (spiegel(&wert) != &wert || spiegel(NULL) != NULL) return 11;\n"
    "  if (status(0) != 7 || status(9) != 0) return 6;\n"
    "  if (text_lang() != 10) return 7;\n"
    "  if (c_abs(-77) != 77) return 8;\n"
    "  if (viele_kommazahlen(0.0, 0.0, 0.0, 3) != 28.0) return 12;\n"
    "  if (xmm_verfaelscht()) return 13;\n"
    "  if (viele_argumente(-1, 1.5f, NULL, 60000, 2.25, -70000, 1ll << 40, 0.5f, &wert, -9, 4.0, 5.5f, 6.0, 7.0, 8.0, 9.0, 10.0)\n"
    "      != 4100910.0) return 14;\n"
    "  uint32_t haupt_idx = faden_nummer();\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  HANDLE h = (HANDLE)_beginthreadex(NULL, 0, arbeiter, NULL, 0, NULL);\n"
    "  if (!h) return 9;\n"
    "  WaitForSingleObject(h, INFINITE); CloseHandle(h);\n"
    "#else\n"
    "  pthread_t t; if (pthread_create(&t, NULL, arbeiter, NULL) != 0) return 9;\n"
    "  pthread_join(t, NULL);\n"
    "#endif\n"
    "  if (faden_erg != 142 || faden_text != 10 || faden_idx == haupt_idx) return 10;\n"
    "  puts(\"EXPORT_NATIV_OK\");\n"
    "  return 0;\n"
    "}\n";

static SPF_ir_modul_t*
qs_fremd_bib_zu_ir(
    BIS_speicher_t* sp,
    BIS_betriebssystem_t bs,
    BIS_text_t dateiname,
    BIS_text_t quelltext,
    SPF_sicherheits_modus_e modus,
    SPF_opt_stufe_e opt_stufe)
{
    SPF_schöpfer_t sch = spf_schöpfer(sp, sp, bs);
    SPF_diagnostik_t* diag = spf_diagnostik(sp);

    SPF_lexer_t* lex = spf_lexer(sp, dateiname, quelltext);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    spf_diagnostik_übernehmen(sp, diag, &lex->diagnostik);

    SPF_syntax_t* syn = spf_syntax(&sch, dateiname, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);
    spf_diagnostik_übernehmen(sp, diag, &syn->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag)) return NULL;

    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(sp, bis_text("global"), system);
    sem_system_zone_init(sp, system);
    SEM_t* sem = sem_neu(sp, asb, system, global);
    sem_starten(&sch, sem, false);
    spf_diagnostik_übernehmen(sp, diag, sem->diagnostik);
    if (spf_diagnostik_hat_fehler(*diag)) return NULL;

    SPF_comptime_optionen_t ct_opt = { .max_schritte = SPF_COMPTIME_STANDARD_FUEL, .ausgabe = NULL, .ausgabe_puffer = NULL };
    if (!spf_comptime_ausführen(sp, &sch, asb, sem, ct_opt)) return NULL;

    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, &sch, asb, sem);
    senker->sicherheits_modus = modus;
    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    if (modul == NULL) return NULL;
    if (!spf_opt_modul_ausführen(sp, &sch, modul, opt_stufe, diag, NULL)) return NULL;
    return modul;
}

Prüfung_Ergebnis
fremd_prüfer_export_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t nutzer_txt = {.daten = (char*)qs_export_c_nutzer, .größe = (g32)strlen(qs_export_c_nutzer)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_export_nutzer.c"), nutzer_txt), "C-Nutzer schreiben");

    g32 code = -1;
    char ausgabe[4096] = {0};

#if defined(_WIN32) || defined(WIN32)
    const char* bib_pfad = "e/qs_export_sss.dll";
    const char* lib_pfad = "e/qs_export_sss.lib";
    const char* exp_pfad = "e/qs_export_sss.exp";
    const char* obj_pfad = "e/qs_export_sss.obj";
    const char* nutzer_dll_exe = "e/qs_export_nutzer_dll.exe";
    const char* nutzer_st_exe = "e/qs_export_nutzer_st.exe";
#else
    const char* bib_pfad = "e/libqs_export_sss.so";
    const char* obj_pfad = "e/qs_export_sss.o";
    const char* nutzer_dll_exe = "e/qs_export_nutzer_dll";
    const char* nutzer_st_exe = "e/qs_export_nutzer_st";
#endif

    // 1. --bib mit -O0, -O2 sowie mit der eingebetteten Laufzeit (ohne q/rt/sss_rt.c)
    const SPF_opt_stufe_e stufen[3] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2, SPF_OPT_STUFE_O2 };
    for (g32 i = 0; i < 3; ++i)
    {
        BIS_betriebssystem_t lauf_bs = bis_bs();
        SPF_ir_modul_t* modul = qs_fremd_bib_zu_ir(&sp, lauf_bs, bis_text("e/qs_export_sss.sss"),
            bis_text((char*)qs_export_sss_bib), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für Export-Bibliothek fehlt");
        TEST_ANNAHME_GL_G32(SPF_IR_ROUTINE_UNGÜLTIG, modul->haupt_routine_id, "Bibliothek ohne Ausführen hat keine Hauptroutine");

        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_x64_artefakt_t* art = (SPF_x64_artefakt_t*)spf_x64_übersetzen(&sp, modul, diag);
        TEST_ANNAHME(art != NULL && !spf_diagnostik_hat_fehler(*diag), "x64-Übersetzung der Export-Bibliothek");
        TEST_ANNAHME_GL_G32(13, (g32)art->export_anzahl, "Genau 13 Export-Routinen erwartet");

        if (i == 2)
        {
            lauf_bs.DateiExistiert = qs_x64_datei_existiert_nie;
        }
        TEST_ANNAHME(spf_x64_bibliothek_verknüpfen(&sp, &lauf_bs, art, bis_text((char*)bib_pfad), diag),
            "Export-Bibliothek mit --bib verknüpfen");
#if defined(_WIN32) || defined(WIN32)
        TEST_ANNAHME(bis_bs_datei_existiert(&bs, bis_text((char*)bib_pfad)), "DLL muss erzeugt worden sein");
        TEST_ANNAHME(bis_bs_datei_existiert(&bs, bis_text((char*)lib_pfad)), "Importbibliothek .lib muss erzeugt worden sein");
        TEST_ANNAHME(!bis_bs_datei_existiert(&bs, bis_text((char*)exp_pfad)), "Temporäre .exp soll aufgeräumt sein");
        const char* link_args[] = {
            "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-D_CRT_SECURE_NO_WARNINGS",
            "e/qs_export_nutzer.c", lib_pfad, "-o", nutzer_dll_exe
        };
        g32 link_n = 9;
#else
        const char* link_args[] = {
            "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-pthread",
            "e/qs_export_nutzer.c", bib_pfad, "-Wl,-rpath,$ORIGIN", "-o", nutzer_dll_exe
        };
        g32 link_n = 10;
#endif
        ausgabe[0] = '\0';
        code = -1;
        w32 ok_link = bis_bs_prozess_ausführen(&bs, link_args, link_n, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
        if (!ok_link) fprintf(stderr, "C-Nutzer Linken (%d): %s\n", i, ausgabe);
        TEST_ANNAHME(ok_link, "C-Programm gegen exportierte Bibliothek verknüpfen");

        ausgabe[0] = '\0';
        code = -1;
        const char* run_args[] = { nutzer_dll_exe };
        w32 ok_run = bis_bs_prozess_ausführen(&bs, run_args, 1, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
        if (!ok_run) fprintf(stderr, "C-Nutzer Lauf (%d, code=%d): %s\n", i, code, ausgabe);
        TEST_ANNAHME(ok_run && strstr(ausgabe, "EXPORT_NATIV_OK") != NULL,
            "Export-Bibliothek aus C (Haupt- und zweiter Faden) korrekt ausgeführt");

        if (i == 0)
        {
            // Laufzeitfehler (annahme) im Export beendet den Prozess mit Exitcode 1
            ausgabe[0] = '\0';
            code = -1;
            const char* panik_args[] = { nutzer_dll_exe, "panik" };
            TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, panik_args, 2, &code, ausgabe, (g64)sizeof(ausgabe), NULL),
                "Panik-Lauf starten");
            TEST_ANNAHME_GL_G32(1, code, "Panik im Export muss Prozess mit Exitcode 1 beenden");

            // 2. Statische Verknüpfung über -c (Objektdatei + sss_rt.c -DSSS_RT_BIBLIOTHEK)
            TEST_ANNAHME(spf_x64_objekt_schreiben(&bs, art, bis_text((char*)obj_pfad)), "Objektdatei (-c) schreiben");
#if defined(_WIN32) || defined(WIN32)
            const char* st_args[] = {
                "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-D_CRT_SECURE_NO_WARNINGS",
                "-DSSS_RT_BIBLIOTHEK", "-DSSS_RT_OHNE_DLLMAIN",
                "e/qs_export_nutzer.c", obj_pfad, "q/rt/sss_rt.c", "-o", nutzer_st_exe
            };
            g32 st_n = 12;
#else
            const char* st_args[] = {
                "clang", "-std=c17", "-O2", "-fexec-charset=utf-8", "-pthread",
                "-DSSS_RT_BIBLIOTHEK", "-DSSS_RT_OHNE_DLLMAIN",
                "e/qs_export_nutzer.c", obj_pfad, "q/rt/sss_rt.c", "-lm", "-o", nutzer_st_exe
            };
            g32 st_n = 13;
#endif
            ausgabe[0] = '\0';
            code = -1;
            w32 ok_st = bis_bs_prozess_ausführen(&bs, st_args, st_n, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_st) fprintf(stderr, "Statisch (-c) Linken: %s\n", ausgabe);
            TEST_ANNAHME(ok_st, "Statische Verknüpfung über -c Objektdatei");

            ausgabe[0] = '\0';
            code = -1;
            const char* st_run[] = { nutzer_st_exe };
            w32 ok_st_run = bis_bs_prozess_ausführen(&bs, st_run, 1, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_st_run) fprintf(stderr, "Statisch (-c) Lauf (code=%d): %s\n", code, ausgabe);
            TEST_ANNAHME(ok_st_run && strstr(ausgabe, "EXPORT_NATIV_OK") != NULL,
                "Statisch verknüpfte Export-Objektdatei korrekt ausgeführt");
        }
    }

    // 3. CLI: e/sss.exe --backend x64 --bib (ohne Ausführen) und Fehler ohne #export
    {
        BIS_text_t sss_txt = {.daten = (char*)qs_export_sss_bib, .größe = (g32)strlen(qs_export_sss_bib)};
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_cli_bib.sss"), sss_txt), "CLI-Bib-Quelle schreiben");
        const char* ohne_exp = "Hilfe || (x | G32) -> G32 { ergo x + 1. }\n";
        BIS_text_t ohne_txt = {.daten = (char*)ohne_exp, .größe = (g32)strlen(ohne_exp)};
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_cli_ohne_exp.sss"), ohne_txt), "Quelle ohne Export schreiben");
#if defined(_WIN32) || defined(WIN32)
        const char* sss_bin = "e/sss.exe";
        const char* cli_out = "e/qs_cli_bib.dll";
        const char* cli_lib = "e/qs_cli_bib.lib";
#else
        const char* sss_bin = "e/sss";
        const char* cli_out = "e/libqs_cli_bib.so";
#endif
        if (bis_bs_datei_existiert(&bs, bis_text((char*)sss_bin)))
        {
            ausgabe[0] = '\0';
            code = -1;
            const char* cli_args[] = { sss_bin, "--backend", "x64", "--bib", "-o", cli_out, "e/qs_cli_bib.sss" };
            w32 ok_cli = bis_bs_prozess_ausführen(&bs, cli_args, 7, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_cli) fprintf(stderr, "CLI --bib (code=%d): %s\n", code, ausgabe);
            TEST_ANNAHME(ok_cli && bis_bs_datei_existiert(&bs, bis_text((char*)cli_out)), "CLI --bib erzeugt Bibliothek");
#if defined(_WIN32) || defined(WIN32)
            TEST_ANNAHME(bis_bs_datei_existiert(&bs, bis_text((char*)cli_lib)), "CLI --bib erzeugt .lib");
            bis_bs_datei_löschen(&bs, bis_text((char*)cli_lib));
#endif
            bis_bs_datei_löschen(&bs, bis_text((char*)cli_out));

            // Ohne #export muss --bib mit Fehler abbrechen
            ausgabe[0] = '\0';
            code = -1;
            const char* leer_args[] = { sss_bin, "--backend", "x64", "--bib", "-o", cli_out, "e/qs_cli_ohne_exp.sss" };
            TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, leer_args, 7, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code != 0,
                "CLI --bib ohne #export muss scheitern");
            // --version / -v geben »sss <Version>« aus und beenden sich mit 0
            const char* ver_schalter[] = { "--version", "-v" };
            for (g32 vi = 0; vi < 2; ++vi)
            {
                ausgabe[0] = '\0';
                code = -1;
                const char* ver_args[] = { sss_bin, ver_schalter[vi] };
                TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, ver_args, 2, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0 &&
                             strncmp(ausgabe, "sss " SPF_VERSION, strlen("sss " SPF_VERSION)) == 0,
                    "CLI --version / -v gibt die Version aus");
            }
        }
        bis_bs_datei_löschen(&bs, bis_text("e/qs_cli_bib.sss"));
        bis_bs_datei_löschen(&bs, bis_text("e/qs_cli_ohne_exp.sss"));
    }

    // 4. SysV-Objektdatei
    {
        const char* q_sysv_ok =
            "SysVMax || (a | G32; b | G32; c | G32; d | G32; e | G32; f | G32;\n"
            "  x1 | D64; x2 | D64; x3 | D64; x4 | D64; x5 | D64; x6 | D64; x7 | D64; x8 | D64) -> G32 #export »sysv_max«\n"
            "{ ergo a + b + c + d + e + f. }\n";
        SPF_ir_modul_t* m_sysv = qs_fremd_bib_zu_ir(&sp, bs, bis_text("e/qs_sysv_max.sss"),
            bis_text((char*)q_sysv_ok), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
        TEST_ANNAHME(m_sysv != NULL, "IR für SysV-Max fehlt");

        // ELF64 mit Export-Symbol 'sysv_max'
        SPF_diagnostik_t* d_sysv = spf_diagnostik(&sp);
        SPF_x64_artefakt_t* art_sysv = (SPF_x64_artefakt_t*)spf_x64_übersetzen_ziel(&sp, m_sysv, SPF_X64_ZIEL_SYSV, d_sysv);
        TEST_ANNAHME(art_sysv != NULL && !spf_diagnostik_hat_fehler(*d_sysv), "Export mit 14 Parametern für SysV");
        TEST_ANNAHME(art_sysv->objekt.größe > 64 && art_sysv->objekt.daten[0] == 0x7F && art_sysv->objekt.daten[1] == 'E',
            "SysV-Objekt muss gültiges ELF64 sein");
        // Prüfen, dass 'sysv_max' in der ELF64-Datei steht
        w32 gefunden = false;
        for (n64 k = 0; k + 8 <= art_sysv->objekt.größe; ++k)
        {
            if (memcmp(art_sysv->objekt.daten + k, "sysv_max", 8) == 0) { gefunden = true; break; }
        }
        TEST_ANNAHME(gefunden, "ELF64-Objekt muss Export-Symbol 'sysv_max' enthalten");
    }

    // 5. VM: ein Programm mit #export läuft in der VM wie gewohnt
    {
        const char* q_vm =
            "Addiere || (a | G32; b | G32) -> G32 #export »addiere« { ergo a + b. }\n"
            "Ausführen || () -> G32 { #ausgabe Addiere(20; 22) ergo 0. }\n";
        char vm_aus[128] = {0};
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, q_vm, SPF_OPT_STUFE_O0, NULL, vm_aus, (g64)sizeof(vm_aus));
        TEST_ANNAHME(erg.erfolgreich && strstr(vm_aus, "42") != NULL, "Programm mit #export muss in der VM normal laufen");
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_export_nutzer.c"));
    bis_bs_datei_löschen(&bs, bis_text((char*)bib_pfad));
    bis_bs_datei_löschen(&bs, bis_text((char*)obj_pfad));
    bis_bs_datei_löschen(&bs, bis_text((char*)nutzer_dll_exe));
    bis_bs_datei_löschen(&bs, bis_text((char*)nutzer_st_exe));
#if defined(_WIN32) || defined(WIN32)
    bis_bs_datei_löschen(&bs, bis_text((char*)lib_pfad));
#endif

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// C-Header-Erzeugung (--dekl, k/ffi.md 5.6, sss-uaw.4.4):
// Verschachtelte Schablonen (umgekehrte Deklarationsreihenfolge -> topologische Sortierung),
// selbstreferenzierende Knoten, fremd typ, konst/nicht-konst Deduplizierung, feste Felder,
// Varianten-Konstanten, Umlaute/C-Schlüsselwörter und echte Clang-Kompilierung gegen den Header.
static const char qs_dekl_sss_quelle[] =
    "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
    "Kennung || fremd typ.\n"
    "Rechteck || schablone { ecke | Punkt. größe | Punkt. }\n"
    "Punkt || schablone { x | D64. y | D64. }\n"
    "Knoten || schablone { wert | G32. nächster | Option[*Knoten]. }\n"
    "Puffer || schablone { größe | G32. daten | [4]N8. }\n"
    "Status || variante(G32) { Gut = 0. Fehler = 5. GRÖẞER = 7. }\n"
    "PunktSetzen || (p | *Punkt; x | D64; y | D64) #export »punkt_setzen«\n"
    "{\n"
    "  p/x = x. p/y = y.\n"
    "}\n"
    "RechteckFläche || (r | *Rechteck; maß | *Punkt) -> D64 #export »rechteck_flaeche«\n"
    "{\n"
    "  ergo r/größe/x * r/größe/y + maß/x - maß/x.\n"
    "}\n"
    "ListeSumme || (k | Option[*Knoten]) -> G32 #export »liste_summe«\n"
    "{\n"
    "  s | G32 = 0.\n"
    "  lauf | Option[*Knoten] = k.\n"
    "  solange wahr\n"
    "  {\n"
    "    weiche lauf\n"
    "    {\n"
    "      /Etwas(z) => { s = s + z/wert. lauf = z/nächster. }\n"
    "      /Nichts => { raus. }\n"
    "    }\n"
    "  }\n"
    "  ergo s.\n"
    "}\n"
    "PufferSumme || (p | *Puffer; größe | G32; default | G32) -> G32 #export »puffer_summe«\n"
    "{\n"
    "  a | G32 = p/daten[0]. b | G32 = p/daten[1].\n"
    "  ergo p/größe + a + b + größe + default.\n"
    "}\n"
    "Prüfe || (x | G32) -> Status #export »pruefe«\n"
    "{\n"
    "  wenn x < 0 { ergo Status/Fehler. }\n"
    "  ergo Status/Gut.\n"
    "}\n"
    "KennungLeer || (g | Option[*Kennung]) -> Option[*Kennung] #export »kennung_leer«\n"
    "{\n"
    "  ergo g.\n"
    "}\n"
    "Version || () -> N32 #export »version«\n"
    "{\n"
    "  ergo 42.\n"
    "}\n";

static const char qs_dekl_c_nutzer[] =
    "#include \"qs_dekl_bib.h\"\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "#include <windows.h>\n"
    "#include <process.h>\n"
    "#else\n"
    "#define _DEFAULT_SOURCE\n"
    "#include <pthread.h>\n"
    "#endif\n"
    "#include <stddef.h>\n"
    "#include <stdio.h>\n"
    "static int32_t faden_summe = 0;\n"
    "static double faden_flaeche = 0.0;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "static unsigned __stdcall dekl_arbeiter(void* arg)\n"
    "{\n"
    "  (void)arg;\n"
    "  Knoten k2 = { 100, NULL };\n"
    "  Knoten k1 = { 23, &k2 };\n"
    "  faden_summe = liste_summe(&k1);\n"
    "  Punkt p = { 1.0, 2.0 };\n"
    "  Rechteck r = { { 0.0, 0.0 }, { 7.0, 8.0 } };\n"
    "  faden_flaeche = rechteck_flaeche(&r, &p);\n"
    "  return 0;\n"
    "}\n"
    "#else\n"
    "static void* dekl_arbeiter(void* arg)\n"
    "{\n"
    "  (void)arg;\n"
    "  Knoten k2 = { 100, NULL };\n"
    "  Knoten k1 = { 23, &k2 };\n"
    "  faden_summe = liste_summe(&k1);\n"
    "  Punkt p = { 1.0, 2.0 };\n"
    "  Rechteck r = { { 0.0, 0.0 }, { 7.0, 8.0 } };\n"
    "  faden_flaeche = rechteck_flaeche(&r, &p);\n"
    "  return NULL;\n"
    "}\n"
    "#endif\n"
    "int main(void)\n"
    "{\n"
    "  Punkt p = { 0.0, 0.0 };\n"
    "  punkt_setzen(&p, 3.0, 4.0);\n"
    "  if (p.x != 3.0 || p.y != 4.0) return 1;\n"
    "  Rechteck r = { { 1.0, 2.0 }, { 5.0, 6.0 } };\n"
    "  if (rechteck_flaeche(&r, &p) != 30.0) return 2;\n"
    "  Knoten k2 = { 30, NULL };\n"
    "  Knoten k1 = { 12, &k2 };\n"
    "  if (liste_summe(&k1) != 42 || liste_summe(NULL) != 0) return 3;\n"
    "  Puffer pf = { 10, { 1, 2, 3, 4 } };\n"
    "  if (puffer_summe(&pf, 5, 7) != 25) return 4;\n"
    "  if (pruefe(-1) != Status_Fehler || pruefe(1) != Status_Gut) return 5;\n"
    "  if (kennung_leer(NULL) != NULL) return 6;\n"
    "  if (version() != 42u) return 7;\n"
    "#if defined(_WIN32) || defined(WIN32)\n"
    "  HANDLE h = (HANDLE)_beginthreadex(NULL, 0, dekl_arbeiter, NULL, 0, NULL);\n"
    "  if (!h) return 8;\n"
    "  WaitForSingleObject(h, INFINITE); CloseHandle(h);\n"
    "#else\n"
    "  pthread_t t; if (pthread_create(&t, NULL, dekl_arbeiter, NULL) != 0) return 8;\n"
    "  pthread_join(t, NULL);\n"
    "#endif\n"
    "  if (faden_summe != 123 || faden_flaeche != 56.0) return 9;\n"
    "  puts(\"DEKL_OK\");\n"
    "  return 0;\n"
    "}\n";

Prüfung_Ergebnis
fremd_prüfer_export_dekl_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    // 1. Direkte Erzeugung über spf_c_dekl_erzeugen und Strukturprüfung
    {
        SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_lexer_t* lex = spf_lexer(&sp, bis_text("e/qs_dekl_bib.sss"), bis_text((char*)qs_dekl_sss_quelle));
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
        SPF_syntax_t* syn = spf_syntax(&sch, bis_text("e/qs_dekl_bib.sss"), glieder);
        SYN_asb_t* asb = spf_syn_starten(syn, 0);
        SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
        SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
        sem_system_zone_init(&sp, system);
        SEM_t* sem = sem_neu(&sp, asb, system, global);
        sem_starten(&sch, sem, false);
        TEST_ANNAHME(!spf_diagnostik_hat_fehler(*sem->diagnostik), "Semantik der --dekl-Quelle muss fehlerfrei sein");

        BIS_text_t header = {0};
        TEST_ANNAHME(spf_c_dekl_erzeugen(&sp, sem, bis_text("e/qs_dekl_bib.h"), &header, diag),
            "spf_c_dekl_erzeugen muss gelingen");
        TEST_ANNAHME(strstr(header.daten, "#ifndef SSS_DEKL_QS_DEKL_BIB_H") != NULL, "Include-Guard fehlt");
        TEST_ANNAHME(strstr(header.daten, "#include <stdint.h>") != NULL, "<stdint.h> fehlt");
        TEST_ANNAHME(strstr(header.daten, "typedef struct Kennung Kennung;") != NULL, "Opaker fremd typ fehlt");
        TEST_ANNAHME(strstr(header.daten, "struct Kennung {") == NULL, "Opaker fremd typ darf keinen struct-Rumpf haben");
        TEST_ANNAHME(strstr(header.daten, "typedef int32_t Status;") != NULL, "Varianten-Typedef fehlt");
        TEST_ANNAHME(strstr(header.daten, "#define Status_Fehler ((Status)5)") != NULL, "Varianten-Konstante fehlt");
        TEST_ANNAHME(strstr(header.daten, "#define Status_GROeSSER ((Status)7)") != NULL, "Umlaut und großes ẞ in ASCII");
        TEST_ANNAHME(strstr(header.daten, "uint32_t version(void);") != NULL, "0-Parameter-Prototyp braucht (void)");
        TEST_ANNAHME(strstr(header.daten, "uint8_t daten[4];") != NULL, "Festes Feld in struct fehlt");

        // Topologische Reihenfolge: struct Punkt vor struct Rechteck, und Punkt nur einmal (konst-Deduplizierung)
        const char* pos_punkt = strstr(header.daten, "struct Punkt {");
        const char* pos_rechteck = strstr(header.daten, "struct Rechteck {");
        TEST_ANNAHME(pos_punkt != NULL && pos_rechteck != NULL && pos_punkt < pos_rechteck,
            "struct Punkt muss vor struct Rechteck definiert werden");
        TEST_ANNAHME(strstr(pos_punkt + 1, "struct Punkt {") == NULL,
            "struct Punkt darf trotz *Punkt und *Punkt nur einmal erscheinen");
    }

    // 2. Negativtest: Datei ohne #export liefert Diagnose
    {
        SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        const char* leer = "Hilfe || (x | G32) -> G32 { ergo x. }\n";
        SPF_lexer_t* lex = spf_lexer(&sp, bis_text("leer.sss"), bis_text((char*)leer));
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
        SPF_syntax_t* syn = spf_syntax(&sch, bis_text("leer.sss"), glieder);
        SYN_asb_t* asb = spf_syn_starten(syn, 0);
        SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
        SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
        sem_system_zone_init(&sp, system);
        SEM_t* sem = sem_neu(&sp, asb, system, global);
        sem_starten(&sch, sem, false);

        BIS_text_t header = {0};
        TEST_ANNAHME(!spf_c_dekl_erzeugen(&sp, sem, bis_text("leer.h"), &header, diag) && spf_diagnostik_hat_fehler(*diag),
            "--dekl ohne #export muss Diagnose liefern");
    }

    // 3. CLI End-to-End: --backend x64 --bib --dekl + Clang -Wall -Wextra -Werror -Wstrict-prototypes + Ausführen
    {
        BIS_text_t q_txt = { .daten = (char*)qs_dekl_sss_quelle, .größe = (g32)strlen(qs_dekl_sss_quelle) };
        BIS_text_t c_txt = { .daten = (char*)qs_dekl_c_nutzer, .größe = (g32)strlen(qs_dekl_c_nutzer) };
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_dekl_bib.sss"), q_txt), "SSS-Quelle schreiben");
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_dekl_nutzer.c"), c_txt), "C-Nutzer schreiben");

#if defined(_WIN32) || defined(WIN32)
        const char* sss_bin = "e/sss.exe";
        const char* bib_pfad = "e/qs_dekl_bib.dll";
        const char* lib_pfad = "e/qs_dekl_bib.lib";
        const char* nutzer_exe = "e/qs_dekl_nutzer.exe";
#else
        const char* sss_bin = "e/sss";
        const char* bib_pfad = "e/libqs_dekl_bib.so";
        const char* nutzer_exe = "e/qs_dekl_nutzer";
#endif
        if (bis_bs_datei_existiert(&bs, bis_text((char*)sss_bin)))
        {
            char ausgabe[4096] = {0};
            g32 code = -1;
            const char* cli_args[] = {
                sss_bin, "--backend", "x64", "--bib", "-o", bib_pfad, "--dekl", "e/qs_dekl_bib.h", "e/qs_dekl_bib.sss"
            };
            w32 ok_cli = bis_bs_prozess_ausführen(&bs, cli_args, 9, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_cli) fprintf(stderr, "CLI --bib --dekl (code=%d): %s\n", code, ausgabe);
            TEST_ANNAHME(ok_cli && bis_bs_datei_existiert(&bs, bis_text("e/qs_dekl_bib.h")),
                "CLI --bib --dekl muss Bibliothek und Header schreiben");

            // Eigenständiges --dekl (ohne --backend x64)
            ausgabe[0] = '\0';
            code = -1;
            const char* solo_args[] = { sss_bin, "--dekl", "e/qs_dekl_solo.h", "e/qs_dekl_bib.sss" };
            w32 ok_solo = bis_bs_prozess_ausführen(&bs, solo_args, 4, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_solo) fprintf(stderr, "CLI --dekl solo (code=%d): %s\n", code, ausgabe);
            TEST_ANNAHME(ok_solo && bis_bs_datei_existiert(&bs, bis_text("e/qs_dekl_solo.h")),
                "Eigenständiges --dekl ohne --backend x64 muss Header schreiben");
            bis_bs_datei_löschen(&bs, bis_text("e/qs_dekl_solo.h"));

            // C-Programm streng gegen den erzeugten Header übersetzen und ausführen
            ausgabe[0] = '\0';
            code = -1;
#if defined(_WIN32) || defined(WIN32)
            const char* cc_args[] = {
                "clang", "-std=c17", "-O2", "-Wall", "-Wextra", "-Werror", "-Wstrict-prototypes",
                "-D_CRT_SECURE_NO_WARNINGS", "-Ie", "e/qs_dekl_nutzer.c", lib_pfad, "-o", nutzer_exe
            };
            g32 cc_n = 13;
#else
            const char* cc_args[] = {
                "clang", "-std=c17", "-O2", "-Wall", "-Wextra", "-Werror", "-Wstrict-prototypes",
                "-pthread", "-Ie", "e/qs_dekl_nutzer.c", bib_pfad, "-Wl,-rpath,$ORIGIN", "-o", nutzer_exe
            };
            g32 cc_n = 14;
#endif
            w32 ok_cc = bis_bs_prozess_ausführen(&bs, cc_args, cc_n, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_cc) fprintf(stderr, "Clang gegen --dekl-Header (code=%d): %s\n", code, ausgabe);
            TEST_ANNAHME(ok_cc, "C-Programm muss warnungsfrei gegen den --dekl-Header übersetzen");

            ausgabe[0] = '\0';
            code = -1;
            const char* run_args[] = { nutzer_exe };
            w32 ok_run = bis_bs_prozess_ausführen(&bs, run_args, 1, &code, ausgabe, (g64)sizeof(ausgabe), NULL) && code == 0;
            if (!ok_run) fprintf(stderr, "C-Nutzer --dekl Lauf (code=%d): %s\n", code, ausgabe);
            TEST_ANNAHME(ok_run && strstr(ausgabe, "DEKL_OK") != NULL,
                "C-Programm gegen --dekl-Header muss korrekt laufen");

            bis_bs_datei_löschen(&bs, bis_text("e/qs_dekl_bib.h"));
            bis_bs_datei_löschen(&bs, bis_text((char*)bib_pfad));
            bis_bs_datei_löschen(&bs, bis_text((char*)nutzer_exe));
#if defined(_WIN32) || defined(WIN32)
            bis_bs_datei_löschen(&bs, bis_text((char*)lib_pfad));
#endif
        }
        bis_bs_datei_löschen(&bs, bis_text("e/qs_dekl_bib.sss"));
        bis_bs_datei_löschen(&bs, bis_text("e/qs_dekl_nutzer.c"));
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// C-Funktionszeiger: C-Bibliothek, Programme und Prüfungen (nutzt die Helfer von oben)
Prüfung_Ergebnis
fremd_prüfer_vereinigung_und_dekl_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    // 1. C-Bibliothek mit echten C-Unions (4, 8, 16, 24 Byte, Zeiger und Wert)
    static const char* c_quelle =
        "#include <stdint.h>\n"
        "#if defined(_WIN32)\n#define E __declspec(dllexport)\n#else\n#define E\n#endif\n"
        "typedef union { uint32_t u; float f; } U4;\n"
        "typedef union { uint64_t u; double d; } U8;\n"
        "typedef union { double d[2]; struct { uint64_t a; uint64_t b; } p; } U16;\n"
        "typedef union { uint64_t w[3]; double d[3]; } U24;\n"
        "E uint32_t qs_u4_bits(U4 x) { return x.u; }\n"
        "E U4 qs_u4_bau(float f) { U4 x; x.f = f; return x; }\n"
        "E double qs_u8_plus(U8 x) { return x.d + 1.0; }\n"
        "E uint64_t qs_u16_sum(U16 x) { return x.p.a + x.p.b; }\n"
        "E U16 qs_u16_bau(uint64_t a, uint64_t b) { U16 x; x.p.a = a; x.p.b = b; return x; }\n"
        "E uint64_t qs_u24_sum(U24 x) { return x.w[0] + x.w[1] + x.w[2]; }\n"
        "E void qs_u4_setzen(U4* p, float f) { p->f = f; }\n";

    static const char* sss_vorlage =
        "Q || #bibliothek »./qs_fremd_u.obj«.\n"
        "U4  || vereinigung { u | N32. f | D32. }\n"
        "U8  || vereinigung { u | N64. d | D64. }\n"
        "P16 || schablone   { a, b | N64. }\n"
        "U16 || vereinigung { d | [2]D64. p | P16. }\n"
        "U24 || vereinigung { w | [3]N64. d | [3]D64. }\n"
        "fremd Q {\n"
        "    qs_u4_bits   || (x | U4) -> N32.\n"
        "    qs_u4_bau    || (f | D32) -> U4.\n"
        "    qs_u8_plus   || (x | U8) -> D64.\n"
        "    qs_u16_sum   || (x | U16) -> N64.\n"
        "    qs_u16_bau   || (a | N64; b | N64) -> U16.\n"
        "    qs_u24_sum   || (x | U24) -> N64.\n"
        "    qs_u4_setzen || (p | *U4; f | D32).\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    u4 | U4 = { /f = 1,0 }.\n"
        "    annahme(qs_u4_bits(u4) == 16b3f800000).\n"
        "    u4b | U4 = qs_u4_bau(2,0).\n"
        "    annahme(u4b/u == 16b40000000).\n"
        "    qs_u4_setzen(&u4b; 0,5).\n"
        "    annahme(u4b/u == 16b3f000000).\n"
        "    u8 | U8 = { /d = 2,5 }.\n"
        "    annahme(qs_u8_plus(u8) == 3,5).\n"
        "    u16 | U16 = qs_u16_bau(100; 234).\n"
        "    annahme(qs_u16_sum(u16) == 334).\n"
        "    u24 | U24 = { /w = { 10; 20; 30 } }.\n"
        "    annahme(qs_u24_sum(u24) == 60).\n"
        "    #ausgabe 9001\n"
        "    ergo 0.\n"
        "}\n";

    BIS_text_t c_txt = { .daten = (char*)c_quelle, .größe = (g32)strlen(c_quelle) };
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_u.c"), c_txt), "Union-C-Quelle schreiben");
    g32 code = -1;
    char meldungen[2048] = {0};
    const char* obj_args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_fremd_u.c", "-o", "e/qs_fremd_u.obj"};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, obj_args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Union-C-Objekt übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd_u.exe";
    const char* dll_args[] = {"clang", "-std=c17", "-O2", "-shared", "e/qs_fremd_u.c", "-o", "e/qs_fremd_uvm.dll"};
    g32 dll_n = 7;
    const char* dll_pfad = "e/qs_fremd_uvm.dll";
#else
    const char* exe = "e/qs_fremd_u";
    const char* dll_args[] = {"clang", "-std=c17", "-O2", "-shared", "-fPIC", "e/qs_fremd_u.c", "-o", "e/libqs_fremd_uvm.so"};
    g32 dll_n = 8;
    const char* dll_pfad = "e/libqs_fremd_uvm.so";
#endif
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, dll_args, dll_n, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Union-C-Shared-Lib übersetzen");

    // Nativ (-O0/-O2)
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd_u.sss"),
            bis_text((char*)sss_vorlage), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für Union-FFI-Programm fehlt");
        char ausgabe[1024] = {0};
        code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Union-FFI nativ verknüpfen");
        TEST_ANNAHME_GL_G32(0, code, "Union-FFI nativ muss 0 liefern");
        TEST_ANNAHME(strstr(ausgabe, "9001") != NULL, "Union-FFI native Ausgabe fehlt");
    }

    // VM (-O0/-O2)
    const char* alt = "./qs_fremd_u.obj";
    const char* neu = "qs_fremd_uvm";
    char* vm_src = sp.Anfordern(&sp, (g64)strlen(sss_vorlage) + 1);
    size_t z = 0;
    for (const char* q = sss_vorlage; *q != '\0';)
    {
        if (strncmp(q, alt, strlen(alt)) == 0)
        {
            memcpy(vm_src + z, neu, strlen(neu));
            z += strlen(neu);
            q += strlen(alt);
        }
        else
        {
            vm_src[z++] = *q++;
        }
    }
    vm_src[z] = '\0';

    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        char ausgabe[1024] = {0};
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, vm_src, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(erg.erfolgreich && erg.rückgabe_ganz == 0 && strstr(ausgabe, "9001") != NULL,
            "Union-FFI in der VM muss exakt wie nativ laufen");
    }

    // 2. --dekl C-Header-Erzeugung mit `typedef union` + `union ... { ... };` und strengem Clang-Check
    {
        static const char* dekl_sss =
            "ZahlBits || vereinigung { ganz | N32. komma | D32. }\n"
            "Ereignis || schablone { art | G32. daten | ZahlBits. }\n"
            "LeseBits || (e | *Ereignis) -> N32 #export »sss_lese_bits« { ergo e/daten/ganz. }\n"
            "Ausführen || () -> G32 { ergo 0. }\n";
        SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_lexer_t* lex = spf_lexer(&sp, bis_text("u_dekl.sss"), bis_text((char*)dekl_sss));
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
        SPF_syntax_t* syn = spf_syntax(&sch, bis_text("u_dekl.sss"), glieder);
        SYN_asb_t* asb = spf_syn_starten(syn, 0);
        SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
        SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
        sem_system_zone_init(&sp, system);
        SEM_t* sem = sem_neu(&sp, asb, system, global);
        sem_starten(&sch, sem, false);
        BIS_text_t header = {0};
        TEST_ANNAHME(spf_c_dekl_erzeugen(&sp, sem, bis_text("e/qs_u_dekl.h"), &header, diag),
            "--dekl für Vereinigung muss Header erzeugen");
        TEST_ANNAHME(qs_fremd_text_enthält(header, "typedef union ZahlBits ZahlBits;"),
            "Header muss typedef union für Vereinigung enthalten");
        TEST_ANNAHME(qs_fremd_text_enthält(header, "union ZahlBits {\n"),
            "Header muss union-Definition enthalten");
        TEST_ANNAHME(qs_fremd_text_enthält(header, "struct Ereignis {\n"),
            "Header muss struct-Definition enthalten");
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_u_dekl.h"), header), "Header schreiben");
        static const char* pruef_c =
            "#include \"qs_u_dekl.h\"\n"
            "_Static_assert(sizeof(ZahlBits) == 4, \"size\");\n"
            "int f(Ereignis* e) { ZahlBits z; z.komma = 1.0f; e->daten = z; return (int)e->daten.ganz; }\n";
        BIS_text_t pc = { .daten = (char*)pruef_c, .größe = (g32)strlen(pruef_c) };
        TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_u_dekl_test.c"), pc), "Prüf-C schreiben");
        // Der Clang-Wrapper von Nix hängt auch hier Argumente für den Linker an; ungenutzt sind sie kein Fehler
        const char* cc[] = {"clang", "-std=c17", "-Wall", "-Wextra", "-Werror", "-Wno-unused-command-line-argument",
            "-fsyntax-only", "-Ie", "e/qs_u_dekl_test.c"};
        code = -1;
        meldungen[0] = '\0';
        TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, cc, 9, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
            "Erzeugter Union-Header muss streng mit Clang C17 kompilieren");
        bis_bs_datei_löschen(&bs, bis_text("e/qs_u_dekl.h"));
        bis_bs_datei_löschen(&bs, bis_text("e/qs_u_dekl_test.c"));
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_u.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_u.obj"));
    bis_bs_datei_löschen(&bs, bis_text((char*)dll_pfad));
    qs_fremd_nebendateien_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

#include "fremd_zeiger_daten.inc"
