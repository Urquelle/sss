#ifndef __DIENSTE_EINGABE_H__
#define __DIENSTE_EINGABE_H__

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"

// Mehrzeilige Eingabe im Terminal (REPL). Kennt weder das Terminal noch die Sprache: Hinein kommen die Bytes der
// Tasten (Sondertasten als VT-Steuerfolgen), heraus kommt der Text samt Steuerfolgen, die ihn zeichnen.

typedef struct DST_puffer_t
{
    char* daten; // immer mit '\0' dahinter
    g64 größe;
    g64 kapazität;
} DST_puffer_t;

typedef enum DST_eingabe_ereignis_e
{
    DST_EINGABE_NICHTS = 0, // es fehlen weitere Bytes
    DST_EINGABE_GEÄNDERT,   // Text oder Cursor: neu zeichnen
    DST_EINGABE_ABGESCHICKT,
    DST_EINGABE_VERWORFEN,  // Strg+C
    DST_EINGABE_LEEREN,     // Strg+L: Bildschirm leeren
    DST_EINGABE_ENDE,       // Strg+D ohne Text
} DST_eingabe_ereignis_e;

// Ein Stück Text in einer Farbe; `stil` ist der Inhalt einer SGR-Folge (»36«, »1;4«)
typedef struct DST_eingabe_farbe_t
{
    g32 von, bis; // Bytes
    const char* stil;
} DST_eingabe_farbe_t;

typedef struct DST_eingabe_stand_t
{
    BIS_text_t text;
    g64 cursor;
} DST_eingabe_stand_t;

// Darf die Eingabetaste diesen Text abschicken?
typedef w32 (*DST_eingabe_vollständig_fn)(void* kontext, BIS_text_t text);

typedef struct DST_eingabe_t
{
    BIS_speicher_t dauer; // der Verlauf
    BIS_speicher_t kurz;  // alles andere, bis zur nächsten Eingabe
    DST_eingabe_vollständig_fn vollständig;
    void* kontext;

    DST_puffer_t tasten; // noch nicht gedeutete Bytes
    w32 fügt_ein;        // zwischen Anfang und Ende eines eingefügten Textes
    DST_puffer_t eingefügt;

    DST_puffer_t text;
    g64 cursor;
    g32 wunsch_spalte; // beim Gehen über kürzere Zeilen; -1: die des Cursors
    DST_puffer_t ablage; // zuletzt mit Strg+K, U oder W gelöscht

    BIS_SegmentFeld(DST_eingabe_stand_t) rückgängig;
    BIS_SegmentFeld(DST_eingabe_stand_t) wiederholen;
    g32 letzte_änderung; // gleichartige Änderungen hintereinander sind ein Schritt

    BIS_SegmentFeld(BIS_text_t) verlauf;
    n64 verlauf_stelle; // == Anzahl: der Entwurf
    BIS_text_t entwurf;
    w32 blättert; // die letzte Taste ging durch den Verlauf

    w32 sucht;
    DST_puffer_t suchtext;
    w32 such_fehlt;

    // Was gerade auf dem Bildschirm steht
    g32 bild_cursor_zeile;
    g32 bild_oben; // erste sichtbare Zeile, wenn nicht alle passen
    g32 bild_spalten;
    g32 bild_zeilen;
    g32 bild_breiten[512]; // je sichtbarer Zeile, für eine neue Fensterbreite
} DST_eingabe_t;

#define DST_EINGABE_VERLAUF_MAX 1000

void dst_eingabe_init(DST_eingabe_t* e, DST_eingabe_vollständig_fn vollständig, void* kontext);
void dst_eingabe_zerstören(DST_eingabe_t* e);

// Beginnt eine leere Eingabe. Schon gelesene, noch nicht gedeutete Tasten gehören ihr
void dst_eingabe_beginnen(DST_eingabe_t* e);
void dst_eingabe_tasten(DST_eingabe_t* e, const char* daten, g64 größe);
// Deutet die nächste Taste. `abgelaufen`: Es kommt nichts mehr nach, ein einzelnes ESC ist also die Taste Esc
DST_eingabe_ereignis_e dst_eingabe_schritt(DST_eingabe_t* e, w32 abgelaufen);
// Gilt bis zur nächsten Änderung
BIS_text_t dst_eingabe_text(const DST_eingabe_t* e);

// Hängt an `ziel` an, was das alte Bild durch das neue ersetzt. `farben` liegen aufsteigend und überlappen nicht.
// `abschluss`: das letzte Bild dieser Eingabe, ganz zu sehen, der Cursor danach in der Zeile darunter
void dst_eingabe_zeichnen(
    DST_eingabe_t* e,
    const DST_eingabe_farbe_t* farben,
    g32 anzahl,
    g32 spalten,
    g32 zeilen,
    w32 abschluss,
    BIS_speicher_t* speicher,
    DST_puffer_t* ziel);
// Der Bildschirm ist leer, der Cursor steht links oben
void dst_eingabe_bild_vergessen(DST_eingabe_t* e);

void dst_puffer_anhängen(BIS_speicher_t* speicher, DST_puffer_t* puffer, const char* daten, g64 größe);

// Unwahr, wenn der Eintrag nicht in den Verlauf gehört: leer, mit führendem Leerzeichen oder wie der letzte
w32 dst_eingabe_verlauf_merken(DST_eingabe_t* e, BIS_text_t text);
// Die Datei hat je Eintrag eine Zeile, Umbrüche stehen darin als »\n«
void dst_eingabe_verlauf_laden(DST_eingabe_t* e, BIS_betriebssystem_t* bs, const char* pfad);
w32 dst_eingabe_verlauf_anhängen(DST_eingabe_t* e, const char* pfad, BIS_text_t text);

#endif
