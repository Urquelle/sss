#ifndef __SPF_SEMANTIK_H__
#define __SPF_SEMANTIK_H__

#include "bis/segment_feld.h"
#include "bis/stapel.h"
#include "bis/tabelle.h"
#include "spf/asb.h"
#include "spf/diagnostik.h"
#include "spf/datentyp.h"
#include "spf/schöpfer.h"
#include "spf/symbol.h"
#include "spf/zone.h"
#include "spf/verzeichnis.h"

#define SEM_MAX_TIEFE 64
// Jeder Rumpf einer Ausprägung zählt seine Tiefe für sich; alle ineinander geprüften zusammen
// bleiben darunter, damit der C-Stapel reicht (gemessen ohne Optimierung: an der Grenze unter 3 von 8 MiB)
#define SEM_MAX_GESAMTTIEFE 256
// So viele `sonst wenn` hintereinander zählen nicht zur Tiefe
#define SEM_MAX_SONST_WENN 200
// So viele 'impl'-Rümpfe werden höchstens ineinander geprüft; weitere werden nachgeholt
#define SEM_MAX_IMPL_RÜMPFE 16
// Steckt eine Vorlage öfter in ihren eigenen Typargumenten (oder stecken dort mehr Zeiger und Felder
// ineinander), gilt das als endlose generische Rekursion
#define SEM_MAX_GENERIK_SCHACHTELUNG 32
// Obergrenze aller Typ-Ausprägungen: verzweigende Rekursionen wüchsen sonst exponentiell
#define SEM_MAX_AUSPRÄGUNGEN 10000
// Aufgeschobene Layouts arbeiten sich ineinander ab, je wartendem Eintrag eine Ebene Stapel; darüber
// hinaus erledigt die schon laufende Schleife den Rest
#define SEM_MAX_LAYOUT_KETTE 64

typedef struct SEM_basis_typen_t       SEM_basis_typen_t;
typedef struct SEM_weiche_kontext_t    SEM_weiche_kontext_t;
typedef struct SEM_impl_methode_t      SEM_impl_methode_t;
typedef struct SEM_impl_assoz_typ_t    SEM_impl_assoz_typ_t;
typedef struct SEM_impl_assoz_konst_t  SEM_impl_assoz_konst_t;
typedef struct SEM_impl_eintrag_t      SEM_impl_eintrag_t;
typedef struct SEM_monomorph_typ_t     SEM_monomorph_typ_t;
typedef struct SEM_monomorph_routine_t SEM_monomorph_routine_t;
typedef struct SEM_später_import_t     SEM_später_import_t;
typedef struct SEM_t                   SEM_t;

// Ein `#import`, der Typen übergibt: er läuft erst, wenn diese Typen samt ihren `impl` feststehen
struct SEM_später_import_t
{
    SYN_knoten_t* anweisung;
    SYN_knoten_t* argumente;
    BIS_text_t name; // leer ohne `Name ||`
    w32 läuft;
    w32 fertig;
    w32 zyklus; // gemeldet
    // Das Modul entsteht gerade außerhalb dieses Teilprogramms und fehlt hier (bedingt_geber.c)
    w32 gesperrt;
};

typedef struct SEM_annahme_t
{
    SYN_knoten_t* bedingung;
    w32 ist_definition; // aus der Definitionsprüfung einer generischen Routine: Typparameter sind offen
} SEM_annahme_t;

struct SEM_impl_methode_t
{
    BIS_text_t name;
    BIS_text_t ir_name;
    SYN_knoten_t* deklaration;
    SEM_symbol_t* symbol;
    w32 ist_methode;
    w32 ego_ist_zeiger;
    w32 ist_vorgabe; // Rumpf aus dem Vertrag: gilt mit den Namen von dessen Modul
    w32 ist_analysiert;
    w32 doppelt; // eine andere Methode des Typs hat dieselben Parameter (gemeldet)
};

struct SEM_impl_assoz_typ_t
{
    BIS_text_t name;
    SEM_datentyp_t* datentyp;
    SPF_spanne_t spanne;
};

struct SEM_impl_assoz_konst_t
{
    SPF_spanne_t spanne;
    BIS_text_t name;
    SEM_datentyp_t* datentyp;
    g64 wert;
    w32 hat_wert;
    SYN_knoten_t* ausdruck;
};

struct SEM_impl_eintrag_t
{
    SYN_knoten_t* deklaration;
    SEM_datentyp_t* vertrag_typ;
    SEM_datentyp_t* ziel_typ;
    w32 ist_generisch_vorlage;
    BIS_text_t modul_quelle;
    SEM_zone_t* modul_zone;
    BIS_SegmentFeld(SEM_impl_methode_t) methoden;
    BIS_SegmentFeld(SEM_impl_assoz_typ_t) assoziierte_typen;
    BIS_SegmentFeld(SEM_impl_assoz_konst_t) assoziierte_konstanten;
    w32 ist_vorbereitet;
    w32 wird_gesucht; // Rekursionsschutz von sem_schranke_erfüllt
    w32 ist_analysiert;
    w32 verworfen; // wie bei den Routinen-Ausprägungen
    w32 super_geprüft; // Super-Verträge und `#annahme` des Vertrags geprüft, auch bei aus Modulen übernommenen
    SEM_zone_t* vertrag_zone; // Modul des Vertrags, dazu `Ego` und dessen Typargumente
    BIS_text_t geerbt_feld; // aus der Einbettung `mit geerbt_feld | Basis.` (semantik_erbe.c), sonst leer
    w32 ist_closure;  // namenlose Schablone eines Lambdas (semantik_closure.c)
    w32 nur_signatur; // die Rümpfe sind noch ungeprüft: ein Aufruf bricht ab (semantik_import.c)
    // Ausprägung, deren Rümpfe noch zu prüfen sind, weil sie beim Vorbereiten eines `impl` entstand
    w32 rumpf_ausstehend;
    SEM_zone_t* bindungs_zone; // ihre Typargumente
    SYN_knoten_t* vorlage; // das `impl[T] …`, aus dem sie entstand: je Typ zählt nur eine, auch über Module hinweg
};

struct SEM_monomorph_typ_t
{
    BIS_text_t schlüssel;
    SEM_datentyp_t* datentyp;
};

struct SEM_monomorph_routine_t
{
    BIS_text_t schlüssel; // Name der Ausprägung, auch in der IR
    BIS_text_t cache_schlüssel; // Vorlage und Typargumente
    SYN_knoten_t* deklaration;
    SEM_symbol_t* symbol;
    SEM_datentyp_t* datentyp;
    w32 verworfen; // mit offenen Parametern entstanden und nicht entscheidbar: nicht übersetzen
};

struct SEM_weiche_kontext_t
{
    SEM_datentyp_t* erwarteter_typ;
    SEM_datentyp_t* ermittelter_typ;
    w32 hat_wert;
    w32 ist_ausdruck;
    SEM_weiche_kontext_t* über;
};

struct SEM_basis_typen_t
{
    SEM_datentyp_t* n8;
    SEM_datentyp_t* n16;
    SEM_datentyp_t* n32;
    SEM_datentyp_t* n64;
    SEM_datentyp_t* n128;

    SEM_datentyp_t* g8;
    SEM_datentyp_t* g16;
    SEM_datentyp_t* g32;
    SEM_datentyp_t* g64;
    SEM_datentyp_t* g128;

    SEM_datentyp_t* dez32;
    SEM_datentyp_t* dez64;

    SEM_datentyp_t* text;
    SEM_datentyp_t* code;
    SEM_datentyp_t* bool_typ;
    SEM_datentyp_t* einheit;
    SEM_datentyp_t* ungültig;
    SEM_datentyp_t* literal_ganzzahl;
    SEM_datentyp_t* literal_g64; // untypisiertes Literal außerhalb von G32
    SEM_datentyp_t* literal_n64; // untypisiertes Literal außerhalb von G64
    SEM_datentyp_t* literal_g128; // außerhalb von N64
    SEM_datentyp_t* literal_n128; // außerhalb von G128
    SEM_datentyp_t* literal_dezimalzahl;

    SEM_symbol_t* symbol_wahr;
    SEM_symbol_t* symbol_unwahr;
    SEM_symbol_t* symbol_nichts;
};

// Programmweiter Aufbau der `umgebung`: Hauptprogramm und Module teilen ihn, weil es zur Laufzeit
// nur eine `umgebung` gibt. Felder werden nur angefügt, Versätze bleiben daher gültig.
typedef struct SEM_umgebung_feld_t SEM_umgebung_feld_t;
struct SEM_umgebung_feld_t
{
    BIS_text_t name;
    g64 versatz;
    SEM_datentyp_t* datentyp;      // Typ der setzenden Deklaration
    struct SYN_knoten_t* standard; // Anfangswert beim Programmstart
    SPF_spanne_t spanne;           // Name in der setzenden Deklaration
    w32 eingebaut;                 // speicherwirt / temp_speicherwirt: Standard vor allem anderen setzen
    struct SEM_t* besitzer;        // Datei der setzenden Deklaration; NULL bei eingebauten
    SEM_umgebung_feld_t* ersetzt;  // Deklaration eines Moduls, deren Standard dieser hier ablöst
};

typedef struct SEM_umgebung_plan_t
{
    BIS_SegmentFeld(SEM_umgebung_feld_t) felder;
    BIS_SegmentFeld(SEM_datentyp_t*) typen; // alle `Umgebung`-Sichten, bekommen dieselbe Größe
    g64 größe;
    g64 ausrichtung;
    w32 panik_benutzt; // außerhalb der Bibliothek wird `panik_steuerung` genannt: Panikstellen rufen sie
    w32 verlauf_benutzt; // ebenso `Stapelverlauf`: Aufrufe merken sich ihre Rufstelle
} SEM_umgebung_plan_t;

// Feste Plätze der eingebauten Felder, auch wenn ein Modul keinen »Speicherwirt« kennt
#define SEM_UMGEBUNG_SPEICHERWIRT_VERSATZ      8
#define SEM_UMGEBUNG_TEMP_SPEICHERWIRT_VERSATZ 24
#define SEM_UMGEBUNG_EINGEBAUT_GRÖSSE          40

// Eine geschriebene Signatur `fremd (…) -> R`; geprüft, sobald alle Layouts feststehen
typedef struct SEM_c_signatur_t
{
    SEM_datentyp_t* datentyp;
    SPF_spanne_t spanne;
} SEM_c_signatur_t;

// Ein `#import "…"` ohne eigenen Namen
typedef struct SEM_offener_import_t
{
    const SYN_knoten_t* knoten; // das `#import`
    struct SPF_modul_t* modul; // NULL: nicht geladen
    w32 mit_argumenten; // `{ /Name = Wert }`: ein `#lade` derselben Datei hätte die Standardwerte
} SEM_offener_import_t;

struct SEM_t
{
    struct SPF_schöpfer_t* schöpfer; // setzt sem_starten
    // Teilprogramm einer Bedingung oder Konstante (spf/bedingt.c); `haupt` bei abhängigem `#wenn`
    w32 ist_teilprogramm;
    SEM_t* haupt;
    SYN_knoten_t* bedingt_wenn; // das abhängige `#wenn`, das gerade entschieden wird
    g32 bedingt_tiefe;
    // Typparameter eines Moduls (semantik_import.c)
    SEM_t* typgeber; // der Importeur: aus ihm stammen die übergebenen Typen und ihre `impl`
    SYN_knoten_t* typgeber_argumente; // sein `{ /Name = Typ }`
    SEM_t* urbild;     // in Teilprogrammen und Aufbauten: das Programm oder Modul, für das sie stehen
    SEM_t* aufrufer;   // im Teilprogramm einer generischen Routine: wer sie ausprägt
    g32 geber_tiefe;   // so viele Aufbauten eines Importeurs liegen darum herum
    w32 rümpfe_geprüft; // ein Importeur, den bedingt_geber.c samt Methodenrümpfen aufgebaut hat
    SPF_diagnostik_t* schranken_diagnostik; // ein übergebener Typ verletzt seine Schranke; sonst NULL
    BIS_SegmentFeld(SEM_später_import_t) späte_importe;
    BIS_SegmentFeld(SEM_offener_import_t) offene_importe;
    w32 umgebung_unfertig; // ihre Felder stehen erst nach den späten Importen fest
    SEM_zone_t* zone;
    SEM_zone_t* system;
    SEM_zone_t* global;
    SEM_basis_typen_t typen;
    SPF_diagnostik_t* diagnostik;
    SYN_asb_t* asb;
    Syn_Deklaration* hauptmethode;
    // Der Rumpf der Hauptmethode samt den Anweisungen der Dateiebene, und darin der geschriebene; sonst NULL
    SYN_knoten_t* hauptblock;
    SYN_knoten_t* hauptrumpf;
    SYN_knoten_t* globale_anweisungen; // Block für `__init`; NULL, wenn sie vor `Ausführen` laufen oder fehlen
    const SYN_knoten_t* adresse_operand; // Operand des `&`, das gerade geprüft wird
    const SYN_knoten_t* aufruf_basis;    // `x/M` in `x/M(…)`, wenn es als Nächstes geprüft wird
    // SSS_fehler_e: Damit kann der laufende Ausdruck scheitern, dann darf eine Erweiterung ihn ersetzen. Die Meldungen
    // dazu stehen ab `fehlt_ab`
    n32 fehlt;
    g32 fehlt_ab;
    g32 markierung_index;
    BIS_stapel_t markierungen;
    w32 marken_aktiv; // INFO: innerhalb einer Routine
    BIS_Feld(SYN_knoten_t*) marken_deklariert; // INFO: <name>. der aktuellen Routine
    BIS_Feld(SYN_knoten_t*) marken_sprünge;    // INFO: sprung-Anweisungen der aktuellen Routine
    SEM_weiche_kontext_t* weiche_kontext;
    SEM_datentyp_t* aktuelle_routine_rückgabe;
    SEM_datentyp_t* aktuelle_routine_typ;
    SEM_datentyp_t* lambda_ohne_rückgabe; // Lambda ohne `->`, dessen Rückgabetyp niemand vorgibt
    g32 prägung_tiefe; // `#prägen`-Ausdrücke, deren Rümpfe gerade ineinander entstehen
    SEM_symbol_t* aktuelle_vorlage; // die generische Routine, deren Ausprägung gerade geprüft wird
    w32 beschriftet_aufrufe; // Definitionsprüfung im eigenen Rumpf der Vorlage (semantik_schranke.c)
    g32 argumente_vorab; // Argumente werden nur zur Auswahl einer Überladung typisiert, Meldungen verfallen
    SEM_datentyp_t* aktuelles_ego_typ;
    SEM_impl_eintrag_t* aktuelles_impl;
    BIS_SegmentFeld(SEM_impl_eintrag_t) impls;
    BIS_tabelle_t* einzelne_methoden; // je Methode, bis zu welchem `impl` keine zweite ihres Namens kam
    BIS_SegmentFeld(SEM_monomorph_typ_t) monomorph_typen;
    BIS_SegmentFeld(SEM_monomorph_routine_t) monomorph_routinen;
    BIS_tabelle_t* monomorph_typen_cache;
    BIS_tabelle_t* monomorph_routinen_cache;
    BIS_tabelle_t* monomorph_impl_cache;
    g32 impl_vorbereitungen; // laufende `sem_impl_eintrag_vorbereiten`: solange keine Rümpfe prüfen
    g32 impl_ausstehend;     // Einträge mit `rumpf_ausstehend`
    w32 impls_erfasst;       // alle `impl` der Dateiebene sind vorbereitet: ab jetzt lassen sich Verträge erben
    w32 generik_endlos;      // gemeldet; danach entstehen keine tiefen Ausprägungen mehr
    g32 layout_kette;        // ineinander laufende Abarbeitungen in sem_layout_beenden
    SEM_datentyp_t* umgebung_typ;
    SEM_symbol_t* umgebung_typ_symbol;
    SEM_symbol_t* umgebung_symbol;
    BIS_Feld(SYN_knoten_t*) umgebung_erweiterungen;
    SEM_umgebung_plan_t* umgebung_plan;
    w32 ist_modul; // per `#import` geladen: der Umgebung-Aufbau ist noch nicht vollständig
    struct SPF_modul_t* modul; // dessen Eintrag im Modulspeicher, sonst NULL
    BIS_SegmentFeld(SEM_datentyp_t*) umgebung_importe; // `Umgebung`-Sichten der importierten Module
    g32 rekursion_tiefe;
    g32 tiefe_darunter; // Tiefe der Rümpfe, in denen der laufende Rumpf entsteht
    g32 sonst_wenn_tiefe;
    w32 zu_tief_gemeldet; // je Deklaration eine Meldung genügt
    g32 impl_rumpf_tiefe; // ineinander laufende Prüfungen von 'impl'-Rümpfen
    w32 impl_nachholen;   // die vorgemerkten Rümpfe werden gerade abgearbeitet
    // Abhängige `#wenn` (semantik_bedingt.c)
    w32 ergebnis_mit_typen; // `#!` darf `*Selbst/Symbol` liefern: der Lauf eines `#anpassen` (spf/anpassen.c)
    BIS_tabelle_t* anpassungen; // je Routine und Argumenten das Ergebnis ihres `#anpassen`; NULL ohne eines
    BIS_text_t anpassung_grund; // damit hat das zuletzt gefragte `#anpassen` abgelehnt
    w32 anpassung_zu_tief;      // ein `#anpassen` weiter innen hat die Grenze der Verschachtelung erreicht
    w32 unentschieden;           // eine Bedingung hing an offenen Parametern
    g32 in_definitionsprüfung;   // dort haben auch Wertparameter nur angenommene Werte
    w32 unter_zeiger; // die nächste Spezifizierung ist direktes Ziel eines '*'
    w32 hinter_zeiger; // die nächste Spezifizierung braucht kein Layout ('*', '[*]', '[]')
    g32 layout_tiefe; // laufende Layouts von 'schablone' und 'variante'
    BIS_Feld(SEM_datentyp_t*) aufgeschoben; // Zeigerziele, deren Layout auf deren Ende wartet
    g32 aufgeschoben_erledigt;
    BIS_Feld(SEM_c_signatur_t) c_signaturen;
    BIS_Feld(SEM_annahme_t) annahmen; // jedes geprüfte `annahme(…)` (semantik_annahme.c)
    SPF_verzeichnis_t* verzeichnis; // nur im Language-Server gesetzt, sonst NULL
};

SEM_t* sem_neu(BIS_speicher_t* speicher, SYN_asb_t* syn_asb, SEM_zone_t* system, SEM_zone_t* global);
void sem_init(BIS_speicher_t* speicher, SEM_t* semantik, SYN_asb_t* asb, SEM_zone_t* system, SEM_zone_t* global);
BIS_text_t sem_markierung_neu(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t markierung);
void sem_starten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 mit_hauptmethode);
void sem_system_zone_init(BIS_speicher_t* speicher, SEM_zone_t* zone);
void sem_vorspann_registrieren(SPF_schöpfer_t* schöpfer, SEM_zone_t* system);

// Namensverzeichnis: an `anker` (Anfang des Knotens) meint der Name von `symbol` dessen Deklaration
SPF_spanne_t sem_symbol_anker(const SEM_symbol_t* symbol); // die Stelle der Deklaration für den Editor
void sem_verweis(SEM_t* semantik, SPF_spanne_t anker, const SEM_symbol_t* symbol);
// Wie `sem_verweis`, mit eigenem Namen, Art und Deklarationsanker (Felder, Methoden, Marken)
void sem_verweis_auf(SEM_t* semantik, BIS_text_t name, SPF_spanne_t anker, SPF_spanne_t dekl_anker, g32 art, SEM_datentyp_t* datentyp);

// Feld bzw. Variantenfall `name` von `datentyp` an `anker`
void sem_verweis_glied(SEM_t* semantik, const SEM_datentyp_t* datentyp, BIS_text_t name, SPF_spanne_t anker);

// Die bei `anker` deklarierte Methode gehört zur Vertragsmethode bei `gruppe_anker`
void sem_verweis_gruppe(SEM_t* semantik, BIS_text_t name, SPF_spanne_t anker, SPF_spanne_t gruppe_anker);

// Für Typangaben, die nie ausgewertet werden (Köpfe generischer `impl`, Typ einer Konstanten):
// schlägt die Namen nur nach. `generik` sind die Parameter, die darin vorkommen dürfen, oder NULL.
void sem_verweise_typ(SEM_t* semantik, SYN_knoten_t* spez, const BIS_feld_t* generik, g32 tiefe);

// Merkt zur eben gemeldeten »unbekannt«-Meldung, wo nach `name` gesucht wurde
void sem_korrektur_name(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, BIS_text_t name, w32 nur_typen);

SEM_symbol_t* sem_registrieren_symbol(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, BIS_text_t name, SEM_symbol_t* symbol);

// Lässt per `#lade` eingebundene Dateien aus, die ein `#import` ohne Namen schon mitbringt
void sem_importierte_dateien_auslassen(struct SPF_schöpfer_t* schöpfer, SEM_t* semantik);
void sem_importe_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik);
void sem_deklarationen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_symbole_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, w32 mit_hauptmethode);
void sem_datentypen_abschließen(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_datentyp_abschließen(BIS_speicher_t* speicher, struct SEM_t* semantik, SEM_symbol_t* symbol, SEM_datentyp_t* datentyp, w32 basis_eines_zeigers);
void sem_globale_anweisungen_der_hauptmethode_zuordnen(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_globale_anweisungen_analysieren(BIS_speicher_t* speicher, SEM_t* semantik);
void sem_symbol_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_variable_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_routine_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_variante_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
void sem_schablone_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration, w32 zirkularität_ignorieren);
void sem_vertrag_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, SYN_knoten_t* deklaration);
// Kennung des Moduls, in dem der Typ deklariert ist: Dieselbe Datei ergibt in jedem Modul eigene Typen
BIS_text_t sem_typ_modulkennung(const SEM_datentyp_t* dt);
// Derselbe Typ, auch wenn jedes Teilprogramm ihn neu anlegt; ohne Blick auf Typargumente
w32 sem_gleiche_deklaration(const SEM_datentyp_t* a, const SEM_datentyp_t* b);
// Schreibweise eines Typs, für Metadaten und mit `schlüssel` als eindeutiger Schlüssel (semantik_generik.c)
BIS_text_t sem_typ_text(BIS_speicher_t* speicher, SEM_datentyp_t* dt, w32 schlüssel, g32 tiefe);
w32 sem_typ_implementiert_vertrag(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
SEM_symbol_t* sem_lambda_symbol(const SYN_knoten_t* k); // namenlose Routine eines Lambdas, sonst NULL
SEM_impl_eintrag_t* sem_impl_suchen(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag);
w32 sem_typ_kompatibel_mit_dyn(SEM_t* semantik, SEM_datentyp_t* ziel, SEM_datentyp_t* quelle, w32 implizit);
// An welchem Platz der Methodentabelle von `vertrag` die Adresse der Tabelle des Obervertrags `ober` steht; -1: nirgends
g32 sem_dyn_ober_platz(const SEM_datentyp_t* vertrag, const SEM_datentyp_t* ober);

// Die Namen eines Standardwerts gelten dort, wo die Routine deklariert ist, nicht beim Aufrufer.
// `umgebung` bleibt dabei die zur Laufzeit gerade gültige. Die erste Deklaration zählt.
void sem_standardwerte_herkunft_merken(SYN_knoten_t* routine_dekl, SEM_zone_t* zone);
w32 sem_anweisung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* über);
void sem_deklaration_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t name, SYN_knoten_t* knoten);
SEM_datentyp_t* sem_spezifizierung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* spezifizierung);
void sem_ausdruck_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ausdruck, SEM_datentyp_t* erwarteter_datentyp);

// C-Standardpromotion eines variablen Arguments einer C-variadischen Routine (k/ffi.md 5.3)
SEM_datentyp_t* sem_fremd_c_promotion(SEM_t* semantik, SEM_datentyp_t* dt);
SEM_symbol_t* sem_bezeichner_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, BIS_text_t bezeichner);
void sem_muster_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_muster_knoten_t* muster, SEM_datentyp_t* datentyp);

void sem_import_verarbeiten(SPF_schöpfer_t* schöpfer, SEM_t* semantik, BIS_text_t dateiname);

void sem_zone_betreten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone);
void sem_zone_verlassen(SEM_t* semantik);

#endif
