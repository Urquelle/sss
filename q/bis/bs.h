#ifndef __BIS_BS_H__
#define __BIS_BS_H__

#include "bis/definitionen.h"
#include "bis/text.h"

#include <stdio.h>

typedef struct BIS_betriebssystem_t BIS_betriebssystem_t;
typedef struct BIS_datei_t BIS_datei_t;

typedef enum BIS_konsole_kanal_t
{
    BIS_KONSOLE_EINGABE = 0,
    BIS_KONSOLE_AUSGABE = 1,
    BIS_KONSOLE_FEHLER = 2,
} BIS_konsole_kanal_t;

// Liefert genullten Speicher; die Arena (bis/speicher.c) verlässt sich darauf
#define BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(Name) void* (Name)(g64 größe)
typedef BIS_BETRIEBSSYSTEM_SPEICHER_ANFORDERN(BIS_Betriebssystem_Speicher_Anfordern);

#define BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(Name) void (Name)(void* zgr)
typedef BIS_BETRIEBSSYSTEM_SPEICHER_FREIGEBEN(BIS_Betriebssystem_Speicher_Freigeben);

#define BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(Name) w32 (Name)(BIS_text_t dateiname, BIS_datei_t* erg)
typedef BIS_BETRIEBSSYSTEM_DATEI_EINLESEN(BIS_Betriebssystem_Datei_Einlesen);

#define BIS_BETRIEBSSYSTEM_DATEI_SCHREIBEN(Name) w32 (Name)(BIS_text_t dateiname, BIS_text_t inhalt)
typedef BIS_BETRIEBSSYSTEM_DATEI_SCHREIBEN(BIS_Betriebssystem_Datei_Schreiben);

#define BIS_BETRIEBSSYSTEM_DATEI_EXISTIERT(Name) w32 (Name)(BIS_text_t dateiname)
typedef BIS_BETRIEBSSYSTEM_DATEI_EXISTIERT(BIS_Betriebssystem_Datei_Existiert);

#define BIS_BETRIEBSSYSTEM_DATEI_LÖSCHEN(Name) w32 (Name)(BIS_text_t dateiname)
typedef BIS_BETRIEBSSYSTEM_DATEI_LÖSCHEN(BIS_Betriebssystem_Datei_Löschen);

#define BIS_BETRIEBSSYSTEM_KONSOLE_INIT(Name) void (Name)(void)
typedef BIS_BETRIEBSSYSTEM_KONSOLE_INIT(BIS_Betriebssystem_Konsole_Init);

#define BIS_BETRIEBSSYSTEM_KONSOLE_IST_TERMINAL(Name) w32 (Name)(BIS_konsole_kanal_t kanal)
typedef BIS_BETRIEBSSYSTEM_KONSOLE_IST_TERMINAL(BIS_Betriebssystem_Konsole_Ist_Terminal);

#define BIS_BETRIEBSSYSTEM_KONSOLE_SCHREIBEN(Name) w32 (Name)(BIS_konsole_kanal_t kanal, BIS_text_t text)
typedef BIS_BETRIEBSSYSTEM_KONSOLE_SCHREIBEN(BIS_Betriebssystem_Konsole_Schreiben);

#define BIS_BETRIEBSSYSTEM_KONSOLE_ZEILE_LESEN(Name) w32 (Name)(char* puffer, g64 puffer_größe, g64* länge_erg)
typedef BIS_BETRIEBSSYSTEM_KONSOLE_ZEILE_LESEN(BIS_Betriebssystem_Konsole_Zeile_Lesen);

#define BIS_BETRIEBSSYSTEM_ZEIT_NS(Name) n64 (Name)(void)
typedef BIS_BETRIEBSSYSTEM_ZEIT_NS(BIS_Betriebssystem_Zeit_Ns);

#define BIS_BETRIEBSSYSTEM_PROZESS_AUSFÜHREN(Name) w32 (Name)( \
    const char* const* argumente, \
    g32 anzahl, \
    g32* rückgabe_code_erg, \
    char* ausgabe_puffer, \
    g64 ausgabe_größe, \
    g64* ausgabe_länge_erg)
typedef BIS_BETRIEBSSYSTEM_PROZESS_AUSFÜHREN(BIS_Betriebssystem_Prozess_Ausführen);

struct BIS_datei_t
{
    BIS_text_t name;
    g64 größe;
    BIS_text_t inhalt;
    w32 ist_besitzer;
};

struct BIS_betriebssystem_t
{
    BIS_Betriebssystem_Speicher_Anfordern* Anfordern;
    BIS_Betriebssystem_Speicher_Freigeben* Freigeben;
    BIS_Betriebssystem_Datei_Einlesen* DateiEinlesen;
    BIS_Betriebssystem_Datei_Schreiben* DateiSchreiben;
    BIS_Betriebssystem_Datei_Existiert* DateiExistiert;
    BIS_Betriebssystem_Datei_Löschen* DateiLöschen;
    BIS_Betriebssystem_Konsole_Init* KonsoleInit;
    BIS_Betriebssystem_Konsole_Ist_Terminal* KonsoleIstTerminal;
    BIS_Betriebssystem_Konsole_Schreiben* KonsoleSchreiben;
    BIS_Betriebssystem_Konsole_Zeile_Lesen* KonsoleZeileLesen;
    BIS_Betriebssystem_Zeit_Ns* ZeitNs;
    BIS_Betriebssystem_Prozess_Ausführen* ProzessAusführen;
};

BIS_betriebssystem_t bis_bs(void);

// Ersetzt die Argumente von main() durch ihre UTF-8-Fassung. Unter Windows liefert main()
// sie in der ANSI-Codepage; unter POSIX bleiben sie unverändert. Der Speicher lebt bis
// zum Prozessende.
void bis_bs_argumente_utf8(int* argc, char*** argv);
BIS_datei_t bis_datei(BIS_text_t name, g64 größe, BIS_text_t inhalt);

// Datei-Hilfsfunktionen
void bis_bs_datei_freigeben(BIS_betriebssystem_t* bs, BIS_datei_t* datei);
w32 bis_bs_datei_schreiben(BIS_betriebssystem_t* bs, BIS_text_t dateiname, BIS_text_t inhalt);
w32 bis_bs_datei_existiert(BIS_betriebssystem_t* bs, BIS_text_t dateiname);
w32 bis_bs_datei_größe(BIS_text_t dateiname, g64* größe_erg);
w32 bis_bs_datei_löschen(BIS_betriebssystem_t* bs, BIS_text_t dateiname);
// Benennt in einem Schritt um und ersetzt `nach`, falls vorhanden. Unter Windows scheitert das, solange ein
// anderer Prozess `nach` geöffnet hat
w32 bis_bs_datei_umbenennen(const char* von, const char* nach);
// Schreibt ans Ende der Datei; eine neue ist nur für den Benutzer lesbar
w32 bis_bs_datei_anhängen(const char* pfad, BIS_text_t text);

// Konsolen-Kapselung
void bis_bs_konsole_init(BIS_betriebssystem_t* bs);
w32 bis_bs_konsole_ist_terminal(BIS_betriebssystem_t* bs, BIS_konsole_kanal_t kanal);
w32 bis_bs_konsole_schreiben(BIS_betriebssystem_t* bs, BIS_konsole_kanal_t kanal, BIS_text_t text);
w32 bis_bs_konsole_zeile_lesen(BIS_betriebssystem_t* bs, char* puffer, g64 puffer_größe, g64* länge_erg);

// Für einen Zeileneditor: Tasten kommen einzeln, ohne Echo und ohne Signale (Strg+C ist das Byte 3). `unwahr`, wenn
// Eingabe oder Ausgabe kein Terminal ist oder es keine Steuerfolgen versteht. `ein` unwahr stellt den Stand davor her
w32 bis_bs_konsole_roh(w32 ein);
// Liest im rohen Betrieb, was getippt wurde: UTF-8, Sondertasten als Steuerfolgen wie unter VT100. Wartet höchstens
// `millisekunden`, unter 0 beliebig lange. 0: nichts gekommen oder das Fenster hat eine neue Größe, -1: Ende
g64 bis_bs_konsole_tasten_lesen(char* puffer, g64 größe, g32 millisekunden);
w32 bis_bs_konsole_größe(g32* spalten, g32* zeilen);

// Hochaufloesende monoton steigende Zeitmessung
n64 bis_bs_zeit_ns(BIS_betriebssystem_t* bs);
d64 bis_bs_zeit_differenz_s(n64 start_ns, n64 ende_ns);
d64 bis_bs_zeit_differenz_ms(n64 start_ns, n64 ende_ns);
d64 bis_bs_zeit_differenz_us(n64 start_ns, n64 ende_ns);

// Kindprozess starten und auf Abschluss warten (z. B. Linker / native Programme)
w32 bis_bs_prozess_ausführen(
    BIS_betriebssystem_t* bs,
    const char* const* argumente,
    g32 anzahl,
    g32* rückgabe_code_erg,
    char* ausgabe_puffer,
    g64 ausgabe_größe,
    g64* ausgabe_länge_erg);

// Plattformunabhaengige Pfadaufloesung (fuer #lade, #import & Diagnostik)
w32 bis_bs_pfad_ist_trenner(char z);
w32 bis_bs_pfad_ist_absolut(BIS_text_t pfad);
BIS_text_t bis_bs_pfad_verzeichnis(BIS_text_t pfad);
BIS_text_t bis_bs_pfad_dateiname(BIS_text_t pfad);
w32 bis_bs_pfad_normalisieren(BIS_text_t pfad, char* ziel, g64 ziel_größe, g64* länge_erg);
w32 bis_bs_pfad_auflösen(
    BIS_text_t basis_datei,
    BIS_text_t ziel_pfad,
    char* ziel,
    g64 ziel_größe,
    g64* länge_erg);
w32 bis_bs_vollständiger_pfad(const char* dateiname, char* ziel, g64 ziel_größe);
w32 bis_bs_arbeitsverzeichnis(char* ziel, g64 ziel_größe);
// Verzeichnis der laufenden ausführbaren Datei (UTF-8, ohne abschließenden Trenner)
w32 bis_bs_programm_verzeichnis(char* ziel, g64 ziel_größe);
// Pfad des Programms, das `bis_bs_prozess_ausführen` unter diesem Namen (unter Windows mit ».exe«) startet
w32 bis_bs_programm_suchen(const char* name, char* ziel, g64 ziel_größe);
// Verzeichnis des Benutzers für Dateien, die sich jederzeit neu erzeugen lassen; legt es an. `unwahr`, wenn es keins gibt.
// Windows: %LOCALAPPDATA%/sss/zwischenspeicher, sonst $XDG_CACHE_HOME/sss oder ~/.cache/sss
w32 bis_bs_zwischenspeicher_verzeichnis(char* ziel, g64 ziel_größe);
// Verzeichnis des Benutzers für das, was ein Programm sich merkt (Verlauf der REPL); legt es an, nur für ihn lesbar.
// Windows: %LOCALAPPDATA%/sss, sonst $XDG_STATE_HOME/sss oder ~/.local/state/sss
w32 bis_bs_zustand_verzeichnis(char* ziel, g64 ziel_größe);
// Ordner des Benutzers für Erweiterungen des Erstellers; legt ihn nicht an. `unwahr`, wenn es keinen gibt.
// Windows: %LOCALAPPDATA%/sss/erweiterungen, sonst $XDG_DATA_HOME/sss/erweiterungen oder ~/.local/share/sss/erweiterungen
w32 bis_bs_erweiterungen_verzeichnis(char* ziel, g64 ziel_größe);

// Ruft `besuchen` für jeden Eintrag eines Verzeichnisses auf (ohne ».« und »..«); unwahr, wenn es
// sich nicht lesen lässt. Verknüpfte Verzeichnisse werden ausgelassen, damit kein Kreis entsteht.
typedef void BIS_Verzeichnis_Besuch(const char* name, w32 ist_verzeichnis, void* kontext);
w32 bis_bs_verzeichnis_auflisten(const char* pfad, BIS_Verzeichnis_Besuch* besuchen, void* kontext);

// Legt ein Verzeichnis an, dessen übergeordnetes es gibt; wahr auch, wenn es schon da ist
w32 bis_bs_verzeichnis_anlegen(const char* pfad);
// Löscht ein leeres Verzeichnis; `unwahr`, wenn noch etwas darin liegt
w32 bis_bs_verzeichnis_löschen(const char* pfad);

// Gemeinsame Bibliotheken (DLL bzw. .so); `pfad` ist UTF-8
void* bis_bs_bibliothek_laden(const char* pfad);
// Genau diese Datei. `pfad` ist vollständig; was sie selbst braucht, sucht Windows neben ihr und im System, aber weder
// im Arbeitsverzeichnis noch über PATH
void* bis_bs_bibliothek_laden_genau(const char* pfad);
void* bis_bs_bibliothek_symbol(void* bibliothek, const char* name);
void bis_bs_bibliothek_schließen(void* bibliothek);
// Ausführbare Kopie von `code`; erst beschreibbar, dann nur noch les- und ausführbar
void* bis_bs_code_anlegen(const n8* code, g64 größe);
void bis_bs_code_freigeben(void* code, g64 größe);
// Adressraum für Maschinencode, der nach und nach dazukommt; NULL, wenn es keinen gibt
void* bis_bs_code_bereich_anlegen(g64 größe);
// Kopiert `code` an `versatz`. Die berührten Seiten sind währenddessen nur beschreibbar, danach nur les- und
// ausführbar: Kein Faden darf in diesem Augenblick auf ihnen laufen.
w32 bis_bs_code_bereich_schreiben(void* bereich, g64 versatz, const n8* code, g64 größe);
void bis_bs_code_bereich_freigeben(void* bereich, g64 größe);

// Adressraum, von dem nur kostet, was benutzt wird; NULL, wenn es keinen gibt. Vor dem ersten Zugriff belegen: dann ist er
// genullt. Was schon belegt ist, behält dabei seinen Inhalt
void* bis_bs_bereich_reservieren(n64 größe);
w32 bis_bs_bereich_belegen(void* anfang, n64 größe);
void bis_bs_bereich_freigeben(void* bereich, n64 größe);

// Fähigkeiten der Plattform; unter WebAssembly fehlen beide
w32 bis_bs_hat_fäden(void);
// Versteht die Ausgabe Terminal-Verknüpfungen (OSC 8)?
w32 bis_bs_hat_verknüpfungen(void);

// Kopiert `größe` Bytes ab `quelle`; `unwahr` statt eines Absturzes, wenn sie dort nicht alle lesbar sind
w32 bis_bs_speicher_lesen(const void* quelle, void* ziel, g64 größe);

// Trennt stdin und stdout des Prozesses von dem, was das laufende Programm benutzt: `ein` und `aus` sind danach die
// ursprünglichen. Das Programm schreibt (auch stderr) in eine Leitung mit dem Ende `programm` und liest aus einer, die
// `eingabe` füllt; wird `eingabe` geschlossen, sieht es das Ende. `einwurf` schreibt in dieselbe Leitung wie das Programm,
// wohin dessen stdout auch zeigt; `programm` endet erst, wenn auch `einwurf` geschlossen ist
w32 bis_bs_leitungen_trennen(FILE** ein, FILE** aus, FILE** programm, FILE** eingabe, FILE** einwurf);
// Das Programm liest seine Eingabe ab jetzt aus dieser Datei (UTF-8); `unwahr`, wenn sie sich nicht öffnen lässt
w32 bis_bs_eingabe_aus_datei(const char* pfad);
// Schließt die Ausgabe des Programms: Ohne `einwurf` endet `programm`, sobald alles gelesen ist
void bis_bs_leitungen_programm_schließen(void);
// Beendet den Prozess, auch wenn Fäden noch in einer Leitung lesen; `exit` würde auf deren Ströme warten.
// Schreibt nichts mehr weg, was in Puffern liegt
void bis_bs_prozess_abbrechen(int code);
// Liest, was da ist (mindestens ein Byte); 0 am Ende
g64 bis_bs_leitung_lesen(FILE* leitung, char* puffer, g64 größe);
// Schreibt alles ungepuffert und wartet, wenn die Leitung voll ist; `unwahr`, wenn niemand mehr liest
w32 bis_bs_leitung_schreiben(FILE* leitung, const char* daten, g64 größe);

// Binär-Modus für stdin/stdout (für JSON-RPC/LSP ohne CRLF-Umwandlung unter Windows)
void bis_bs_konsole_binär_modus(void);

// Plattformübergreifende Nebenläufigkeit (Win32 CreateThread/SRWLOCK/CV, POSIX pthread)
typedef void (*BIS_faden_fn)(void* kontext);

typedef struct BIS_faden_t BIS_faden_t;
struct BIS_faden_t
{
    _Alignas(void*) n8 roh[32];
    BIS_faden_fn funktion;
    void* kontext;
    w32 gültig;
};

typedef struct BIS_sperre_t BIS_sperre_t;
struct BIS_sperre_t
{
    _Alignas(void*) n8 roh[80];
};

typedef struct BIS_rw_sperre_t BIS_rw_sperre_t;
struct BIS_rw_sperre_t
{
    _Alignas(void*) n8 roh[208];
};

typedef struct BIS_bedingung_t BIS_bedingung_t;
struct BIS_bedingung_t
{
    _Alignas(void*) n8 roh[80];
};

// So viele Kerne darf der Prozess benutzen, mindestens 1
n32 bis_bs_cpu_kerne(void);
void bis_bs_schlafen_ms(n32 millisekunden);

// Kurze Wartezeiten in Folge; unter Windows weit genauer als `bis_bs_schlafen_ms`
typedef struct BIS_takt_t BIS_takt_t;
struct BIS_takt_t
{
    void* uhr;
};

void bis_bs_takt_init(BIS_takt_t* takt);
void bis_bs_takt_warten(BIS_takt_t* takt, n32 mikrosekunden);
void bis_bs_takt_zerstören(BIS_takt_t* takt);

w32 bis_bs_faden_starten(BIS_faden_t* faden, BIS_faden_fn funktion, void* kontext);
w32 bis_bs_faden_warten(BIS_faden_t* faden);

void bis_bs_sperre_init(BIS_sperre_t* sperre);
void bis_bs_sperre_zerstören(BIS_sperre_t* sperre);
void bis_bs_sperre_sperren(BIS_sperre_t* sperre);
void bis_bs_sperre_entsperren(BIS_sperre_t* sperre);

void bis_bs_rw_sperre_init(BIS_rw_sperre_t* sperre);
void bis_bs_rw_sperre_zerstören(BIS_rw_sperre_t* sperre);
void bis_bs_rw_sperre_lesen_sperren(BIS_rw_sperre_t* sperre);
void bis_bs_rw_sperre_lesen_entsperren(BIS_rw_sperre_t* sperre);
void bis_bs_rw_sperre_schreiben_sperren(BIS_rw_sperre_t* sperre);
void bis_bs_rw_sperre_schreiben_entsperren(BIS_rw_sperre_t* sperre);

void bis_bs_bedingung_init(BIS_bedingung_t* bedingung);
void bis_bs_bedingung_zerstören(BIS_bedingung_t* bedingung);
void bis_bs_bedingung_warten(BIS_bedingung_t* bedingung, BIS_sperre_t* sperre);
void bis_bs_bedingung_wecken_einen(BIS_bedingung_t* bedingung);
void bis_bs_bedingung_wecken_alle(BIS_bedingung_t* bedingung);

#endif
