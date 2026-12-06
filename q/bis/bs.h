#ifndef __BIS_BS_H__
#define __BIS_BS_H__

#include "bis/definitionen.h"
#include "bis/text.h"

typedef struct BIS_betriebssystem_t BIS_betriebssystem_t;
typedef struct BIS_datei_t BIS_datei_t;

typedef enum BIS_konsole_kanal_t
{
    BIS_KONSOLE_EINGABE = 0,
    BIS_KONSOLE_AUSGABE = 1,
    BIS_KONSOLE_FEHLER = 2,
} BIS_konsole_kanal_t;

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
};

BIS_betriebssystem_t bis_bs(void);
BIS_datei_t bis_datei(BIS_text_t name, g64 größe, BIS_text_t inhalt);

// Datei-Hilfsfunktionen
void bis_bs_datei_freigeben(BIS_betriebssystem_t* bs, BIS_datei_t* datei);
w32 bis_bs_datei_schreiben(BIS_betriebssystem_t* bs, BIS_text_t dateiname, BIS_text_t inhalt);
w32 bis_bs_datei_existiert(BIS_betriebssystem_t* bs, BIS_text_t dateiname);
w32 bis_bs_datei_löschen(BIS_betriebssystem_t* bs, BIS_text_t dateiname);

// Konsolen-Kapselung
void bis_bs_konsole_init(BIS_betriebssystem_t* bs);
w32 bis_bs_konsole_ist_terminal(BIS_betriebssystem_t* bs, BIS_konsole_kanal_t kanal);
w32 bis_bs_konsole_schreiben(BIS_betriebssystem_t* bs, BIS_konsole_kanal_t kanal, BIS_text_t text);
w32 bis_bs_konsole_zeile_lesen(BIS_betriebssystem_t* bs, char* puffer, g64 puffer_größe, g64* länge_erg);

// Hochaufloesende monoton steigende Zeitmessung
n64 bis_bs_zeit_ns(BIS_betriebssystem_t* bs);
d64 bis_bs_zeit_differenz_s(n64 start_ns, n64 ende_ns);
d64 bis_bs_zeit_differenz_ms(n64 start_ns, n64 ende_ns);
d64 bis_bs_zeit_differenz_us(n64 start_ns, n64 ende_ns);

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

#endif
