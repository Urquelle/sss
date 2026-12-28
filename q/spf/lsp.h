#ifndef __SPF_LSP_H__
#define __SPF_LSP_H__

#include <stdio.h>

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/json.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/glied.h"
#include "spf/quelle.h"
#include "spf/schöpfer.h"
#include "spf/semantik.h"

#define SPF_LSP_COMPTIME_FUEL 10000ULL

typedef struct SPF_lsp_dokument_t SPF_lsp_dokument_t;
typedef struct SPF_lsp_server_t   SPF_lsp_server_t;

struct SPF_lsp_dokument_t
{
    w32 aktiv;
    char* uri_puffer;
    g64 uri_länge;
    char* pfad_puffer;
    g64 pfad_länge;
    char* text_puffer;
    g64 text_länge;
    g64 version;

    // Gecachter Analyse-Schnappschuss (bei jedem Update neu erzeugt & sauber freigegeben)
    w32 hat_analyse;
    BIS_speicher_t analyse_arena;
    SPF_quelle_t* quelle;
    struct SPF_lexer_t* lexer;
    BIS_Feld(SPF_glied_t*) glieder; // von `lexer`
    SYN_asb_t* asb;
    SEM_t* semantik;
    SPF_schöpfer_t schöpfer;
    SPF_diagnostik_t* diagnostik;
    SPF_verzeichnis_t* verzeichnis;
};

struct SPF_lsp_server_t
{
    BIS_betriebssystem_t bs;
    BIS_speicher_t dauer_speicher;
    w32 arena_aktiv;
    BIS_SegmentFeld(SPF_lsp_dokument_t) dokumente;
    BIS_SegmentFeld(BIS_text_t) ordner; // Arbeitsordner aus `initialize`
    struct SPF_erweiterungen_t* erweiterungen; // NULL: keine laden; gehört dem Aufrufer
    BIS_tabelle_t* ersatz;              // nur während der Konfliktprüfung: Pfadschlüssel -> BIS_text_t*
    w32 kann_annotationen;              // Editor zeigt Änderungen zur Bestätigung an
    g32 fäden;
    n64 comptime_fuel;
    w32 initialisiert;
    w32 heruntergefahren;
    w32 beenden;
    g32 exit_code;
};

SPF_lsp_server_t* spf_lsp_server_erstellen(BIS_speicher_t* speicher);
void spf_lsp_server_init(SPF_lsp_server_t* server, BIS_betriebssystem_t bs, g32 fäden);
void spf_lsp_server_zerstören(SPF_lsp_server_t* server);

// Hilfsfunktionen für URIs & UTF-16-Positionen
w32 spf_lsp_uri_zu_pfad(BIS_text_t uri, char* ziel, g64 ziel_größe, g64* länge_erg);
w32 spf_lsp_pfad_zu_uri(BIS_text_t pfad, char* ziel, g64 ziel_größe, g64* länge_erg);
g32 spf_lsp_position_zu_byte(const SPF_quelle_t* quelle, g32 zeile_0, g32 zeichen_utf16_0);

// Dokument-Overlay-Zugriff (für Tests & Bibliotheksnutzung)
SPF_lsp_dokument_t* spf_lsp_dokument_suchen_uri(SPF_lsp_server_t* server, BIS_text_t uri);
SPF_lsp_dokument_t* spf_lsp_dokument_suchen_pfad(SPF_lsp_server_t* server, BIS_text_t pfad);

// Einzelne JSON-RPC-Nachricht verarbeiten; schreibt 0..N Content-Length-Frames in ausgabe
w32 spf_lsp_nachricht_verarbeiten(
    SPF_lsp_server_t* server,
    BIS_text_t json_nachricht,
    BIS_json_schreiber_t* ausgabe);

// Liest an der C-Laufzeit vorbei: Wer in `fread` wartet, hält die Sperre des Stroms, und dann hängt in jedem anderen
// Faden `fflush(NULL)`
typedef struct SPF_lsp_eingabe_t SPF_lsp_eingabe_t;
struct SPF_lsp_eingabe_t
{
    FILE* leitung;
    g32 stelle;
    g32 ende;
    char puffer[8192];
};

// Nächste Nachricht (Content-Length-Rahmen); ihre Bytes gibt der Aufrufer mit `bs->Freigeben` frei. `unwahr` am Ende
w32 spf_lsp_nachricht_lesen(BIS_betriebssystem_t* bs, SPF_lsp_eingabe_t* eingabe, BIS_text_t* nachricht);

// Vollständige JSON-RPC-über-stdio-Schleife (Content-Length-Framing)
int spf_lsp_stdio_schleife(SPF_lsp_server_t* server, FILE* eingabe, FILE* ausgabe);

#endif
