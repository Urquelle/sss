// Laufzeit von SSS für Backends, die eine Objektdatei liefern (SSS_LIEFERT_OBJEKT in sss_erweiterung.h).
//
// Der Ersteller bindet die Objektdatei mit dieser Laufzeit. Sie enthält `main`; die Objektdatei muss nichts davon benutzen,
// aber liefern, was unter »Von der Objektdatei« steht. Vorbild ist d/erweiterungen/clang.c.
#ifndef SSS_LAUFZEIT_H
#define SSS_LAUFZEIT_H

#include <stdint.h>

// So liegen Texte und Sichten im Speicher; SSS_TYP_TEXT ist die Adresse davon
typedef struct sss_rt_text_t
{
    const char* daten;
    int64_t länge; // in Bytes
} sss_rt_text_t;

typedef struct sss_rt_modul_t
{
    int64_t umgebung_größe; // SSS_programm_t.umgebung_bytes
    const char* const* texte_daten; // die festen Texte, für sss_rt_panik
    const int64_t* texte_längen;
    int64_t texte_anzahl;
    void (*init_routine)(void* umgebung); // SSS_programm_t.vorbereitung; NULL: keine
} sss_rt_modul_t;

// Eine Zahl mit 128 Bit: struct sss_u128 { uint64_t lo, hi; }
typedef struct sss_u128 sss_u128;

// --- Von der Objektdatei -------------------------------------------------------------------------

// Hat das Programm eine Startroutine. Der Ablauf:
//   sss_rt_init, sss_rt_faden_vorbereiten, sss_rt_umgebung_laden, die Vorbereitung rufen, sss_rt_modul_bereit, Start rufen.
// Parameter der Startroutine vom Typ ZEIGER bekommen sss_rt_alloka(64), alle anderen 0. Das Ergebnis wird das des
// Programms, bei einer Kommazahl ohne Nachkommastellen, ohne Rückgabe 0
extern int64_t sss_einstieg(void);
// Ruft die SSS-Routine an dieser Adresse mit einem ZEIGER und der umgebung. Immer nötig
extern void sss_faden_schale(void* routine, void* daten, void* umgebung);
// Bei `--bib` dazu jede Routine mit SSS_ROUTINE_EXPORT unter ihrem `symbol`; sie beginnt mit sss_rt_export_betreten

// --- Start und umgebung --------------------------------------------------------------------------

void sss_rt_init(int64_t umgebung_größe, const char* const* texte_daten, const int64_t* texte_längen, int64_t texte_anzahl);
void sss_rt_faden_vorbereiten(int64_t umgebung_größe);
void sss_rt_modul_bereit(void);
void* sss_rt_umgebung_laden(void); // die des Fadens
void sss_rt_umgebung_merken(void* umgebung); // SSS_BEFEHL_UMGEBUNG_MERKEN
// Beide liefern die umgebung, mit der es weitergeht: im Einstieg eines Rückrufs und im Einstieg eines Exports
void* sss_rt_callback_betreten(void);
void* sss_rt_export_betreten(const sss_rt_modul_t* modul);

// Startet das Programm Fasern (SSS_BEFEHL_FASER_STARTEN), gehören sie um jeden Aufruf einer fremden Routine, außer um die, die
// die Adresse von errno holen (»_errno«, »__errno_location«). Nach sss_rt_fremd_ende läuft die Faser vielleicht auf einem
// anderen Faden
void sss_rt_fremd_anfang(void);
void sss_rt_fremd_ende(void);
// In Programmen mit Fasern am Ende jedes Einstiegs aus C, auch eines Exports. Bis dahin bleibt die Faser auf ihrem Faden
void sss_rt_callback_verlassen(void);
// Der Überwacher unterbricht Fasern, die lange rechnen. Entweder nennt das Backend vor sss_rt_faser_starten den Maschinencode,
// in dem er sie an jedem Befehl anhalten darf: Dort steht kein Wert, der dem Faden gehört, und unter RSP liegt nichts. Oder der
// Code ruft in Schleifen sss_rt_faser_unterbrechen, sobald sss_rt_faser_bitte nicht 0 ist
void sss_rt_faser_code(const void* anfang, const void* ende);
extern int32_t sss_rt_faser_bitte;
void sss_rt_faser_unterbrechen(void);

// --- Fallen und Meldungen ------------------------------------------------------------------------

void sss_rt_panik_grund(int64_t grund); // 1 Überlauf, 2 Division, 3 Rest durch 0, 4 Speicher, 5 ungültiger Zugriff
void sss_rt_panik(int64_t text);        // Nummer eines festen Texts
void sss_rt_panik_text(const sss_rt_text_t* text);
void sss_rt_panik_ende(void); // schon gemeldet, nur beenden
void sss_rt_leck_melden(int64_t offen, int64_t doppelt);
void sss_rt_protokoll_zeile(const sss_rt_text_t* stufe, const sss_rt_text_t* nachricht);
void sss_rt_prozessor_pruefen(void); // vor allem anderen, wenn das Programm SSE4.2 braucht
int64_t sss_rt_prozessor_kann(int64_t stufe);

// --- Speicher ------------------------------------------------------------------------------------

// Ein Stapel je Faden, genullt und auf 8 Bytes ausgerichtet. Die Marke gibt alles danach Geholte wieder frei; bis zum
// nächsten sss_rt_alloka bleibt es lesbar
void* sss_rt_alloka(int64_t größe);
int64_t sss_rt_marke_laden(void);
void sss_rt_marke_setzen(int64_t marke);
// Diese prüfen auf Adresse 0 (Falle 5)
void sss_rt_kopieren(void* ziel, const void* quelle, int64_t größe); // dürfen sich überlappen
void sss_rt_nullen(void* ziel, const void* ungenutzt, int64_t größe);
void sss_rt_speicher_setzen(void* ziel, int64_t byte, int64_t größe);
int64_t sss_rt_speicher_vergleichen(const void* a, const void* b, int64_t größe); // -1, 0 oder 1
int64_t sss_rt_text_vergleich(const sss_rt_text_t* a, const sss_rt_text_t* b);     // -1, 0 oder 1

// Je Faden 32 Plätze für mehrere Rückgabewerte. Ein Backend darf es auch anders lösen
void sss_rt_ergebnis_setzen(int64_t platz, int64_t wert);
int64_t sss_rt_ergebnis_laden(int64_t platz);

// --- Fäden ---------------------------------------------------------------------------------------

int64_t sss_rt_faden_starten(void* routine, void* daten, uint64_t stapel_größe, const void* umgebung);
void sss_rt_faden_warten(int64_t kennung);
void sss_rt_faden_loslösen(int64_t kennung);

// --- Fasern --------------------------------------------------------------------------------------

int64_t sss_rt_faser_starten(void* routine, void* daten, uint64_t stapel_größe, const void* umgebung);
void sss_rt_faser_nachgeben(void);
int64_t sss_rt_adresse_warten(const int64_t* adresse, int64_t erwartet, int64_t nanos);
void sss_rt_adresse_wecken(const int64_t* adresse, int64_t anzahl);
int64_t sss_rt_faser_dienst(int64_t welcher, int64_t argument); // Netzabfrage, nur für std/netz

// --- Zahlen --------------------------------------------------------------------------------------

double sss_rt_mathe_wurzel(double x);
double sss_rt_mathe_sin(double x);
double sss_rt_mathe_kos(double x);
double sss_rt_mathe_tan(double x);
double sss_rt_mathe_asin(double x);
double sss_rt_mathe_akos(double x);
double sss_rt_mathe_atan(double x);
double sss_rt_mathe_exp(double x);
double sss_rt_mathe_log(double x);
double sss_rt_mathe_log2(double x);
double sss_rt_mathe_log10(double x);
double sss_rt_mathe_boden(double x);
double sss_rt_mathe_decke(double x);
double sss_rt_mathe_runde(double x);
double sss_rt_mathe_abs(double x);
double sss_rt_mathe_atan2(double x, double y);
double sss_rt_mathe_potenz(double x, double y);

// `art`: 0 plus, 1 minus, 2 mal, 3 geteilt, 4 Rest, 5 schieben nach links, 6 nach rechts; dazu 256 mit Vorzeichen, 512
// Überlauf prüfen. `versuchen` liefert den Grund für sss_rt_panik_grund oder 0, `rechnen` ruft es selbst
void sss_rt_128_rechnen(int64_t art, sss_u128* ziel, const sss_u128* a, const sss_u128* b);
int64_t sss_rt_128_versuchen(int64_t art, sss_u128* ziel, const sss_u128* a, const sss_u128* b);
double sss_rt_128_nach_d64(const sss_u128* a, int64_t vorzeichen);
void sss_rt_128_von_d64(int64_t bits, sss_u128* ziel, int64_t vorzeichen); // `bits`: die der Kommazahl

// --- Ausgabe (SSS_BEFEHL_AUSGABE) ----------------------------------------------------------------

// Mit Zeilenende (SSS_AUSGABE_WERT)
void sss_rt_ausgabe_ganz(int64_t wert);
void sss_rt_ausgabe_nat(uint64_t wert);
void sss_rt_ausgabe_bool(int64_t wert);
void sss_rt_ausgabe_d32(double wert);
void sss_rt_ausgabe_dezimal(double wert); // D64
void sss_rt_ausgabe_128(const sss_u128* a, int64_t vorzeichen);
void sss_rt_ausgabe_text(const sss_rt_text_t* text);
// Ohne (SSS_AUSGABE_TEIL), zwischen Anfang und Ende
void sss_rt_ausgabe_anfang(void);
void sss_rt_ausgabe_ende(void);
void sss_rt_ausgabe_teil_ganz(int64_t wert);
void sss_rt_ausgabe_teil_nat(uint64_t wert);
void sss_rt_ausgabe_teil_bool(int64_t wert);
void sss_rt_ausgabe_teil_d32(double wert);
void sss_rt_ausgabe_teil_d64(double wert);
void sss_rt_ausgabe_teil_128(const sss_u128* a, int64_t vorzeichen);
void sss_rt_ausgabe_teil_text(const sss_rt_text_t* text);
void sss_rt_ausgabe_roh_text(const sss_rt_text_t* text); // ohne »«
void sss_rt_roh_ausgabe(const uint8_t* sicht);           // Adresse eines sss_rt_text_t
void sss_rt_dezimal_bytes(uint8_t* puffer);              // wie `Dezimalpuffer` in std/ea.sss

#endif // SSS_LAUFZEIT_H
