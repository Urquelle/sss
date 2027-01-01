#ifndef __SPF_syn_H__
#define __SPF_syn_H__

#include "bis/feld.h"
#include "bis/tabelle.h"
#include "spf/fehler.h"
#include "spf/diagnostik.h"
#include "spf/glied.h"
#include "spf/asb.h"
#include "spf/asb_kinder.h"
#include "spf/schöpfer.h"

#define SPF_SYNTAX_MAX_TIEFE 48
// So viele zweistellige Operatoren dürfen ineinander stecken; `a + b + c` hängt links ineinander, also auch so
// viele hintereinander. Die Semantik läuft solche Ketten in einer Schleife ab, spätere Schritte (Senker, Klonen,
// Annahmen) steigen je Operator eine Ebene ab.
#define SPF_SYNTAX_MAX_OPERATOREN 1000

typedef struct SPF_syntax_t SPF_syntax_t;

// Ein `#einfügen` (k/code-generation.md). Der Text wird gelesen, als stünde er dort: mit dem, was der Parser an dieser
// Stelle über die Umgebung weiß
typedef struct SPF_einfügung_t
{
    struct SYN_knoten_t* knoten;
    SPF_syntax_t* syntax; // die Analyse des Texts; NULL: noch nicht ausgewertet
    g32 art;              // die Liste, in der es steht (SPF_liste_e in syntax.c)
    w32 ist_lokal;        // `#lokal #einfügen …`
    BIS_text_t fremd_bibliothek;
    SPF_spanne_t fremd_bibliothek_spanne;
    struct SYN_knoten_t* fremd_bereich;
    BIS_feld_t block_parameter;
    w32 hat_block_parameter;
    g32 export_sperre;
    w32 in_vertrag;
    // Im Ausdruck: der Klammerknoten, der das Ergebnis aufnimmt, und was sonst an dieser Stelle gilt
    struct SYN_knoten_t* klammer;
    g32 in_bedingung;
    g32 rekursion_tiefe;
    g32 operatoren; // Tiefe der Operatoren im Text samt den Texten darum herum
    // In einem `fremd`-Block: Dorthin zurück reicht das erneute Einlesen (spf_syn_herkunft_block)
    SPF_syntax_t* block;
    g32 block_anfang;
    g32 block_ende;
} SPF_einfügung_t;

struct SPF_syntax_t
{
    SPF_diagnostik_t diagnostik;
    BIS_text_t quelle;
    SPF_schöpfer_t* schöpfer;
    BIS_Feld(SPF_glied_t*) glieder;
    // Der Block von `glieder`, aus dem zuletzt gelesen wurde, und der Index seines ersten Glieds (spf_syn_glied_an)
    BIS_feld_block_t* glied_block;
    g32 glied_block_ab;
    g32 glied_index;
    g32 rekursion_tiefe;
    w32 tiefe_fehler_gemeldet;
    g32 operator_tiefe; // tiefste Schachtelung zweistelliger Operatoren in den zuletzt gelesenen Teilausdrücken
    w32 operator_fehler_gemeldet;
    g32 bedingt_tiefe;   // > 0 in einem Zweig von `#wenn`
    // Übersetzungseinheit: Liste aller `#wenn` und Konstanten; geladene Dateien teilen sie sich
    struct SPF_auflösung_t* auflösung;
    w32 nachlesen;       // erneutes Einlesen: Entscheidungen übernehmen, nichts eintragen
    w32 hat_parameter;   // die Datei hat schon ein `#parameter`
    w32 hat_programmparameter;
    w32 deklaration_als_anweisung; // die nächste Deklaration darf eine Konstante sein
    w32 deklaration_als_mitglied;  // die nächste Deklaration ist ein Feld oder eine Methode: ihr Name steht hinter '/'
    g32 in_bedingung;              // > 0 in der Bedingung von `#wenn`: `T | Vertrag` ist ein Operator
    w32 in_import_argumenten;      // die nächste Werteliste gehört zu `#import`: ihre Werte können Typen sein
    BIS_text_t fremd_bibliothek;   // des `fremd`-Blocks, der gerade gelesen wird
    SPF_spanne_t fremd_bibliothek_spanne;
    struct SYN_knoten_t* fremd_bereich;
    g32 export_sperre;   // > 0 in einem Rumpf oder Mitglied: `#export` gilt nur auf der obersten Ebene
    // Per `#lade` eingebundene Dateien der Übersetzungseinheit; geladene Dateien teilen sie sich
    BIS_tabelle_t* geladene;
    // `?`-Markierungen der Parameterliste, die gerade gelesen wird; sonst NULL (dort ist `?` ein Fehler)
    BIS_feld_t* block_parameter; // `[T]` des `impl` oder `vertrag`, dessen Mitglieder gerade eingelesen werden
    BIS_feld_t* markierungen;
    BIS_feld_t* anpassbar; // im Block von `#anpassen`: die Generik-Parameter der Routine; sonst NULL
    // Kinder für `$1`, `$2` in der Vorlage einer Erweiterung; ab dem zweiten Mal kommt eine Kopie
    struct SYN_eigener_t* einsätze;
    w32* einsätze_benutzt;
    BIS_feld_t* eingesetzt; // SYN_knoten_t.id dessen, was für Platzhalter eingesetzt ist; NULL: wird nicht gebraucht
    w32 in_vertrag;        // Mitglieder eines `vertrag` oder `impl … für …`
    SYN_code_t* code;      // liest dieser Parser den Inhalt eines `#code`, dann dessen Lücken, sonst NULL
    g32 code_tiefe;        // so viele `#code` stehen um die Stelle herum
    const SPF_einfügung_t* einfügung; // der Text stammt aus diesem `#einfügen`; NULL: aus einer Datei
};

SPF_syntax_t* spf_syntax(SPF_schöpfer_t* schöpfer, BIS_text_t quelle, BIS_Feld(SPF_glied_t*) glieder);
SYN_asb_t* spf_syn_starten(SPF_syntax_t* syntax, g32 index);
// Liest den vorbereiteten Text eines `#einfügen` (spf/einfügung.h) als Elemente seiner Liste nach `dann`.
// `nachlesen` wie bei der Datei: Entscheidungen übernehmen, nichts eintragen
void spf_syn_einfügung_einlesen(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 nachlesen);
// Die Datei, in der jemand den Text geschrieben oder das `#einfügen` gesetzt hat: Darauf beziehen sich Pfade
BIS_text_t spf_syn_quelle_ursprung(const SPF_syntax_t* syntax);

// Liest einen Wert vom Typ `Code` (Form: spf/syntax_code.c), den Inhalt von `lexer`. Eine Liste kann leer sein, sonst ist
// es genau ein Ausdruck oder Typ. Nach `unwahr` steht in `meldung` der erste Fehler
w32 spf_syn_code_lesen(
    SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, BIS_Feld(SYN_knoten_t)* gelesen, w32* ist_liste, BIS_text_t* meldung);
// Der Rumpf der Routine `dekl`, wie er im Quelltext steht, sonst NULL: Einen geerbten hat der Ersteller gemacht
SYN_knoten_t* spf_syn_routine_rumpf(const SYN_knoten_t* dekl);
// Liest eine Deklaration noch einmal: das eine Element ab `versatz` im Inhalt von `lexer`. NULL nach einem Fehler, dann
// steht er in `meldung`
SYN_knoten_t* spf_syn_deklaration_nachlesen(
    SPF_schöpfer_t* schöpfer, struct SPF_lexer_t* lexer, g32 versatz, BIS_text_t* meldung);
// Wie syn_kinder_sammeln, dazu der Operand eines `#einfügen` in einem Ausdruck
BIS_Feld(SYN_platz_t) spf_syn_code_kinder(BIS_speicher_t* speicher, SYN_knoten_t* knoten);
// Ein Teil eines Syntaxbaums als Wert vom Typ `Code`: Anweisungen, Deklarationen und Mitglieder als Liste, sonst ein
// Ausdruck oder Typ. `eltern` darf fehlen
BIS_text_t spf_syn_knoten_code(
    BIS_speicher_t* speicher, SYN_knoten_t* knoten, SYN_knoten_t* eltern, SYN_kontext_e kontext);
// Liegt die Datei in der mitgelieferten Standardbibliothek?
w32 spf_syn_pfad_ist_mitgeliefert(BIS_text_t pfad);
// Wie ein Programm das Modul der Datei nennt: das der Standardbibliothek als »std/…«
BIS_text_t spf_syn_modulname(BIS_text_t pfad);
// Liest eine Datei der mitgelieferten Bibliothek; `pfad` erhält den gefundenen Ort
w32 spf_syn_bibliothek_pfad(SPF_schöpfer_t* schöpfer, BIS_text_t dateiname, BIS_text_t* pfad);
w32 spf_syn_aus_bibliothek_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t dateiname, BIS_datei_t* datei, BIS_text_t* pfad);

SYN_knoten_t* spf_syn_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_pratt_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 min_bindung);
SYN_knoten_t* spf_syn_postfix_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_basis_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SYN_knoten_t* spf_syn_spezifizierung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SYN_knoten_t* spf_syn_deklaration_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 mit_abschluss /* = true */);
SYN_knoten_t* spf_syn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_block_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_wenn_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_für_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_solange_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_weiche_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_weiche_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_wert_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_muster_knoten_t* spf_syn_muster_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_deklaration_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_final_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_res_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_weiter_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_sprung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_raus_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);
SYN_knoten_t* spf_syn_markierung_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

BIS_Feld(SYN_marke_t*) spf_syn_marken_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax);

SPF_glied_t* spf_syn_glied(SPF_syntax_t* syntax, g32 versatz /* = 0 */);
// Das Glied an dieser Stelle der Datei oder NULL. Nahe beieinander liegende Stellen kosten fast nichts
SPF_glied_t* spf_syn_glied_an(const SPF_syntax_t* syntax, g32 index);
SPF_glied_t* spf_syn_weiter(SPF_syntax_t* syntax, g32 anzahl /* = 1 */);
SPF_glied_t* spf_syn_erwarte(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_art_e art);
w32 spf_syn_passt(SPF_syntax_t* syntax, SPF_glied_art_e art);
w32 spf_syn_ist(SPF_syntax_t* syntax, SPF_glied_art_e art, g32 versatz /* = 0 */);
w32 spf_syn_dateiende(SPF_syntax_t* syntax);
w32 spf_syn_ist_deklarations_anfang(SPF_syntax_t* syntax);
void spf_syn_synchronisieren(SPF_syntax_t* syntax);

g32 spf_syn_glied_zu_binär_op(SPF_glied_t* glied);
g32 spf_syn_glied_zu_unär_op(SPF_glied_t* glied);

#endif

