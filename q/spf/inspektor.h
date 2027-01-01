#ifndef __SPF_INSPEKTOR_H__
#define __SPF_INSPEKTOR_H__

#include "bis/bs.h"
#include "bis/definitionen.h"
#include "bis/text.h"

#include <stdio.h>

// Der Inspektor lässt ein Programm in der VM laufen und hält es an: an Haltepunkten, nach Schritten und bei
// Laufzeitfehlern. Editoren steuern ihn über das Debug Adapter Protocol (DAP).
//
// Fast alles geschieht in dem Faden, der das Programm ausführt: Die VM fragt vor jedem Befehl nach. Steht das Programm,
// beantwortet der Inspektor Nachrichten, bis eine es weiterlaufen lässt. Warten alle Fäden des Programms, fragt niemand;
// dann springt ein eigener Faden ein, der Wächter.

typedef enum SPF_inspektor_lauf_e
{
    SPF_INSPEKTOR_STEHT = 0, // auch vor dem Start und nach dem Ende
    SPF_INSPEKTOR_LÄUFT,
    SPF_INSPEKTOR_RUFT,      // steht, führt aber gerade eine Routine in einem Ausdruck aus
} SPF_inspektor_lauf_e;

typedef struct SPF_inspektor_leitung_t SPF_inspektor_leitung_t;
struct SPF_inspektor_leitung_t
{
    void* kontext;
    // Die nächste Nachricht (JSON ohne Rahmen); sie gilt bis zum nächsten Ruf. `warten` unwahr: nur, wenn schon eine
    // da ist. Liefert `unwahr`, wenn keine da ist; `zu` ist dann wahr, wenn auch keine mehr kommt
    w32 (*Lesen)(void* kontext, w32 warten, BIS_text_t* nachricht, w32* zu);
    // Verschickt eine Nachricht (JSON ohne Rahmen)
    void (*Schreiben)(void* kontext, BIS_text_t nachricht);
    // Das Programm ist fertig: was es ausgegeben hat, soll vor den nächsten Nachrichten ankommen. Darf NULL sein
    void (*ProgrammFertig)(void* kontext);
    // Das Programm hält an: Kehrt zurück, wenn verschickt ist, was es bis hierher ausgegeben hat. Darf NULL sein
    void (*AusgabeAbwarten)(void* kontext);
    // Wechselt zwischen Laufen und Stehen; kommt vor der Nachricht, die es dem Editor sagt. Wartet das Programm auf
    // Eingabe, holt niemand Nachrichten ab: Was dafür bestimmt ist, muss die Leitung selbst zustellen. Darf NULL sein
    void (*Lauf)(void* kontext, SPF_inspektor_lauf_e lauf);
    // Das Programm liest seine Eingabe aus dieser Datei; `unwahr`, wenn sie sich nicht öffnen lässt. Darf NULL sein
    w32 (*EingabeAusDatei)(void* kontext, const char* pfad);
    // Wartet, bis seit dem Stand `gesehen` eine Nachricht kam, die Leitung zu ist oder jemand `Anstoßen` ruft; liefert den
    // neuen Stand. Ruft nur der Wächter. NULL: Es gibt keinen, und ein wartendes Programm hält nicht an
    n64 (*Warten)(void* kontext, n64 gesehen);
    void (*Anstoßen)(void* kontext);
    // Der Editor ist getrennt, aber das Programm hängt in C und endet nicht. Darf NULL sein und muss nicht zurückkehren
    void (*Aufgeben)(void* kontext);
    FILE* programm_ausgabe;
};

typedef struct SPF_inspektor_vorgabe_t SPF_inspektor_vorgabe_t;
struct SPF_inspektor_vorgabe_t
{
    const char* programm;  // NULL: nennt `launch`
    w32 ohne_fremd;        // nie fremden Code ausführen
    g32 sicherheits_modus; // SPF_sicherheits_modus_e, wenn `launch` keinen nennt
    struct SPF_erweiterungen_t* erweiterungen; // NULL: keine laden
    n64 aufruf_ns;         // so lange darf ein Aufruf in einem Ausdruck laufen; 0: fünf Sekunden
};

// Bedient die Leitung bis zu `disconnect` oder bis sie zu ist; liefert den Rückgabewert des Prozesses
int spf_inspektor_ausführen(
    BIS_betriebssystem_t bs, const SPF_inspektor_leitung_t* leitung, const SPF_inspektor_vorgabe_t* vorgabe);

// Dasselbe über stdin und stdout des Prozesses (`sss inspizieren`)
int spf_inspektor_stdio(BIS_betriebssystem_t bs, const SPF_inspektor_vorgabe_t* vorgabe);

#endif
