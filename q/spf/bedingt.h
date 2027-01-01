#ifndef __SPF_BEDINGT_H__
#define __SPF_BEDINGT_H__

// Auflösung von `#wenn` und Übersetzungszeit-Konstanten (k/conditional-compilation.md)

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "spf/asb.h"
#include "spf/schöpfer.h"
#include "spf/syntax.h"

#define SPF_AUFLÖSUNG_MAX_TIEFE 8

typedef enum SPF_auflösung_zustand_e
{
    SPF_AUFLÖSUNG_OFFEN,
    SPF_AUFLÖSUNG_LÄUFT,
    SPF_AUFLÖSUNG_FERTIG,
    SPF_AUFLÖSUNG_FEHLER,
} SPF_auflösung_zustand_e;

typedef struct SPF_auflösung_eintrag_t
{
    SYN_knoten_t* knoten;
    SPF_auflösung_zustand_e zustand;
    // Nur bei den Argumenten eines `#import`
    BIS_text_t dateiname;
    BIS_text_t pfad;  // kanonisch; leer: noch nicht gesucht oder nicht gefunden
    w32 vorgezogen;   // seine Programmparameter stehen fest
} SPF_auflösung_eintrag_t;

// Eine Liste, die ein `#wenn` enthält (`art`: SPF_liste_e in syntax.c); `dekl` nur beim `impl`
typedef struct SPF_auflösung_liste_t
{
    g32 art;
    BIS_feld_t* liste;
    SYN_knoten_t* dekl;
} SPF_auflösung_liste_t;

// Alles, was in einer Übersetzungseinheit (mit ihren per `#lade` eingebundenen Dateien) aufzulösen ist
typedef struct SPF_auflösung_t
{
    SPF_syntax_t* syntax_für_meldungen; // nimmt beim Flachlegen `#fehler` und `#lade`-Fehler auf
    BIS_SegmentFeld(SPF_auflösung_eintrag_t) bedingte; // alle `#wenn`, äußere vor inneren
    BIS_SegmentFeld(SPF_auflösung_eintrag_t) konstanten; // auch alles aus `#parameter`, samt Typparametern
    BIS_SegmentFeld(SPF_auflösung_eintrag_t) importe;    // Argumente `{ /Name = Wert }` der `#import`
    BIS_SegmentFeld(SPF_auflösung_liste_t) listen;
    // Per `#lade` eingebunden, aber schon Teil eines `#import` ohne Namen (semantik_import.c)
    BIS_SegmentFeld(const SPF_syntax_t*) ausgelassene;
} SPF_auflösung_t;

SPF_auflösung_t* spf_auflösung(BIS_speicher_t* speicher);
// Kein `#wenn`, keine Konstante, kein `#import` mit Argumenten
w32 spf_auflösung_ist_leer(const SPF_auflösung_t* auflösung);
w32 spf_auflösung_ist_ausgelassen(const SPF_auflösung_t* auflösung, const SPF_syntax_t* datei);

// Vom Parser aufgerufen
void spf_auflösung_bedingt_merken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten);
void spf_auflösung_entscheidung_übernehmen(SPF_syntax_t* syntax, SYN_knoten_t* knoten);
void spf_auflösung_liste_merken(
    BIS_speicher_t* speicher, SPF_auflösung_t* auflösung, g32 art, BIS_feld_t* liste, SYN_knoten_t* dekl);
// Beim erneuten Einlesen wird stattdessen der schon berechnete Wert übernommen
void spf_auflösung_konstante_merken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten);
// `argumente`: das Kompositum hinter dem Dateinamen; beim erneuten Einlesen wie bei den Konstanten
void spf_auflösung_import_merken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* argumente, BIS_text_t dateiname);
// Beginnt an diesem Glied ein einzelner Parameter aus `#parameter`?
w32 spf_auflösung_ist_parameter(const SPF_syntax_t* syntax, g32 glied_index);

// Entscheidet alle `#wenn` und wertet alle Konstanten aus; vor den Pässen der Semantik
struct SEM_t;
void spf_bedingt_auflösen(SPF_schöpfer_t* schöpfer, struct SEM_t* semantik);

// Entstehen gerade Module, die sich Teilprogramme teilen (bedingt_vorrat.c)?
w32 spf_modulvorrat_lädt(const SPF_schöpfer_t* schöpfer);

#endif
