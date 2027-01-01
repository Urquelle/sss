#ifndef __SPF_DIAGNOSTIK_H__
#define __SPF_DIAGNOSTIK_H__

#include "bis/feld.h"
#include "spf/fehler.h"
#include "spf/spanne.h"

#define SPF_FehlerKennung_Liste \
    X(SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK,                    1, "Ungültiger Ausdruck") \
    X(SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG,                    2, "Ungültige Anweisung") \
    X(SPF_FEHLER_KENNUNG_UNGÜLTIGE_DEKLARATION,                  3, "Ungültige Deklaration") \
    X(SPF_FEHLER_KENNUNG_UNGÜLTIGE_SPEZIFIZIERUNG,               4, "Ungültige Spezifizierung") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTER_AUSDRUCK,                  10, "Unbekannter Ausdruck") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTE_ANWEISUNG,                  11, "Unbekannte Anweisung") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTE_DEKLARATION,                12, "Unbekannte Deklaration") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTE_SPEZIFIZIERUNG,             13, "Unbekannte Spezifizierung") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER,                14, "Unbekannter Bezeichner") \
    X(SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN,          15, "Bezeichner bereits vorhanden") \
    X(SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL,               16, "Datantypen inkompatibel") \
    X(SPF_FEHLER_KENNUNG_DATEI_EINLESEN,                        20, "Datei einlesen") \
    X(SPF_FEHLER_KENNUNG_BEZEICHNER_ERWARTET,                   21, "Bezeichner erwartet") \
    X(SPF_FEHLER_KENNUNG_GLIED_ERWARTET,                        22, "Glied erwartet") \
    X(SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN,            23, "Eigenschaft nicht gefunden") \
    X(SPF_FEHLER_KENNUNG_HAUPTMETHODE_FEHLT,                    24, "Hauptmethode fehlt") \
    X(SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT,                25, "Zirkuläre Abhängigkeit") \
    X(SPF_FEHLER_KENNUNG_DATENTYP_ERMITTELN,                    26, "Datentyp ermitteln") \
    X(SPF_FEHLER_KENNUNG_RÜCKGABE_FEHLT,                        27, "Rückgabe fehlt") \
    X(SPF_FEHLER_KENNUNG_EIGENSCHAFT_VORHANDEN,                 28, "Eigenschaft bereits vorhanden") \
    X(SPF_FEHLER_KENNUNG_KOMPOSITUM_OHNE_SCHABLONE,             29, "Kompositum ohne Schablone") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP,                  30, "Unbekannter Datentyp") \
    X(SPF_FEHLER_KENNUNG_ARITHMETISCHEN_DATENTYP_ERWARTET,      31, "Arithmetischen Datentyp erwartet") \
    X(SPF_FEHLER_KENNUNG_BENAMTE_EIGENSCHAFT,                   32, "Benamte Eigenschaft") \
    X(SPF_FEHLER_KENNUNG_ALLE_BENAMT,                           33, "Alle Benamt") \
    X(SPF_FEHLER_KENNUNG_UNGÜLTIGER_BEREICH_ANWEISUNG,          34, "Ungültiger Bereich Anweisung") \
    X(SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST,              35, "Ausdruck nicht aufgelöst") \
    X(SPF_FEHLER_KENNUNG_NICHT_BENAMTE_EIGENSCHAFT_IM_ANONYMEN_KOMPOSITUM, 36, "Nicht benamte Eigenschaft im anonymen Kompositum") \
    X(SPF_FEHLER_KENNUNG_WEICHE_NICHT_ERSCHÖPFEND,               37, "Weiche nicht erschöpfend") \
    X(SPF_FEHLER_KENNUNG_MUSTER_ODER_BINDUNG,                    38, "OR-Muster Bindung inkompatibel") \
    X(SPF_FEHLER_KENNUNG_VARIANTE_FEHLER,                        39, "Variante fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_VERTRAG_FEHLER,                         40, "Vertrag fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_GENERIK_FEHLER,                         41, "Generik fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT,                    42, "Speichersicherheit verletzt") \
    X(SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG,                       43, "Ereignis-Warnung") \
    X(SPF_FEHLER_KENNUNG_MIT_FEHLER,                             44, "mit fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_VARIADISCH_FEHLER,                      45, "Variadischer Parameter fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_FREMD_FEHLER,                           46, "Fremdschnittstelle fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_ROUTINENWERT_FEHLER,                    47, "Routinenwert fehlerhaft")        \
    X(SPF_FEHLER_KENNUNG_COMPTIME_ERGEBNIS_FEHLER,               48, "#!-Ergebnis nicht übernehmbar") \
    X(SPF_FEHLER_KENNUNG_RESERVIERTER_NAME,                      49, "Reservierter Name") \
    X(SPF_FEHLER_KENNUNG_BEDINGT_FEHLER,                         50, "Bedingte Übersetzung fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_ANNAHME_WIRKUNG,                        51, "Aufruf mit Wirkung in annahme")      \
    X(SPF_FEHLER_KENNUNG_FELDSTANDARD,                           52, "Feldstandard fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_SICHT_AUS_LISTE,                        53, "Sicht aus Elementliste") \
    X(SPF_FEHLER_KENNUNG_UNBEKANNTE_MARKE,                       54, "Unbekannte Sprungmarke") \
    X(SPF_FEHLER_KENNUNG_ADRESSE_VOR_WERT,                       55, "Adresse einer Variablen ohne Wert") \
    X(SPF_FEHLER_KENNUNG_MODULPARAMETER,                         56, "Modulparameter fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_CLOSURE_IN_SCHLEIFE,                    57, "Closure in einer Schleife") \
    X(SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG,                         58, "Mehrfachbindung fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_LOKALER_NAME,                           59, "Lokaler Name") \
    X(SPF_FEHLER_KENNUNG_BIBLIOTHEK_GELADEN,                     60, "Standardbibliothek mit #lade") \
    X(SPF_FEHLER_KENNUNG_ARGUMENTZAHL,                           61, "Falsche Argumentzahl") \
    X(SPF_FEHLER_KENNUNG_NICHT_AUFRUFBAR,                        62, "Nicht aufrufbar") \
    X(SPF_FEHLER_KENNUNG_ZU_VIELE_ELEMENTE,                      63, "Zu viele Elemente") \
    X(SPF_FEHLER_KENNUNG_KEIN_WERT,                              64, "Kein Wert") \
    X(SPF_FEHLER_KENNUNG_ERWEITERUNG,                            65, "Erweiterung fehlerhaft") \
    X(SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG,                    66, "Meldung einer Erweiterung") \
    X(SPF_FEHLER_KENNUNG_KONSTANTE_VERDECKT,                     67, "Muster verdeckt eine Konstante") \
    X(SPF_FEHLER_KENNUNG_ZWEIG_UNERREICHBAR,                     68, "Unerreichbarer Zweig") \
    X(SPF_FEHLER_KENNUNG_SCHIEBEOPERATOR,                        69, "Operator zum Schieben gibt es nicht")
enum
{
#define X(N, W, ...) N = W,
    SPF_FehlerKennung_Liste
#undef X
};

struct SPF_glied_t;
struct SYN_knoten_t;
struct SYN_spezifizierung_t;
struct SEM_datentyp_t;
struct SEM_symbol_t;
struct SEM_zone_t;

// Angaben, aus denen der Language-Server zu einer Meldung eine Schnellkorrektur bildet
typedef enum SPF_korrektur_art_e
{
    SPF_KORREKTUR_NAME,  // unbekannter Name: ähnlichen vorschlagen oder `#lade` ergänzen
    SPF_KORREKTUR_FÄLLE, // `weiche`: fehlende Zweige
    SPF_KORREKTUR_REST,  // Muster ohne `..`
    SPF_KORREKTUR_SCHIEBEN, // `a <| b`: durch `Bit/SchiebeLinks(a; b)` ersetzen
} SPF_korrektur_art_e;

typedef struct SPF_korrektur_t
{
    g32 art;
    BIS_text_t name;                 // NAME: der unbekannte Name; SCHIEBEN: die Routine in std/bit
    struct SEM_zone_t* zone;         // NAME: wo gesucht wurde (samt umgebenden Zonen)
    struct SEM_datentyp_t* datentyp; // NAME: gesucht war ein Mitglied dieses Typs
    w32 nur_typen;                   // NAME: gesucht war ein Datentyp
    w32 nur_zone;                    // NAME: Mitglied eines Moduls oder Typs, nicht die umgebenden Zonen
    SPF_spanne_t links, rechts;      // SCHIEBEN: die beiden Seiten des Operators
    w32 links_geklammert;            // SCHIEBEN: die Seite steht ganz in runden Klammern
    w32 rechts_geklammert;
    SPF_spanne_t außen;              // SCHIEBEN: die Klammer genau um den ganzen Ausdruck (`länge == 0`: keine)
    BIS_feld_t fälle;                // FÄLLE: die fehlenden Muster (BIS_text_t)
} SPF_korrektur_t;

typedef struct SPF_meldung_t SPF_meldung_t;
struct SPF_meldung_t
{
    SPF_spanne_t spanne;
    SPF_fehler_t* fehler;
    SPF_korrektur_t* korrektur; // NULL: keine Schnellkorrektur
};

typedef struct SPF_diagnostik_t SPF_diagnostik_t;
struct SPF_diagnostik_t
{
    BIS_feld_t meldungen;
};

SPF_diagnostik_t* spf_diagnostik(BIS_speicher_t* speicher);
w32 spf_diagnostik_hat_meldungen(SPF_diagnostik_t diagnostik);
w32 spf_diagnostik_hat_fehler(SPF_diagnostik_t diagnostik);
// Gibt es mehr als Warnungen (Fehler oder Hinweise), also Meldungen, die den Lauf beenden?
w32 spf_diagnostik_hat_abbruchgrund(SPF_diagnostik_t diagnostik);
w32 spf_diagnostik_hat_meldung(SPF_diagnostik_t diagnostik, g32 kennung);

void spf_diagnostik_melden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_meldung_t* meldung);
void spf_diagnostik_übernehmen(BIS_speicher_t* speicher, SPF_diagnostik_t* ziel, SPF_diagnostik_t* quelle);
void spf_diagnostik_melden_fehler(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, SPF_fehler_t* fehler);
void spf_diagnostik_melden_warnung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht, g32 kennung);
// Je Stelle und Kennung nur einmal: Eine generische Routine wird für jede Ausprägung geprüft. Kopiert den Text nicht
void spf_diagnostik_melden_warnung_einmal(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht, g32 kennung);
void spf_diagnostik_meldungen_löschen(SPF_diagnostik_t* diagnostik);
void spf_diagnostik_sortieren(SPF_diagnostik_t* diagnostik);
void spf_diagnostik_meldung_ausgeben(SPF_meldung_t m, FILE* ausgabe);
void spf_diagnostik_datei_verknüpfung_ausgeben(char* dateiname, g32 versatz, FILE* ausgabe);

void spf_diagnostik_melden_fehler_kreis(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t text);
void spf_diagnostik_melden_fehler_hauptmethode_fehlt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, BIS_text_t name);
void spf_diagnostik_melden_fehler_ausdruck_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_glied_t* glied);
void spf_diagnostik_melden_fehler_glied_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, g32 erwartet, struct SPF_glied_t* glied);
void spf_diagnostik_melden_fehler_datei_einlesen(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, BIS_text_t dateiname);
void spf_diagnostik_melden_fehler_ungültiger_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck);
void spf_diagnostik_melden_fehler_unbekannter_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck);
void spf_diagnostik_melden_fehler_unbekannte_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* anweisung);
void spf_diagnostik_melden_fehler_unbekannte_deklaration(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* deklaration);
void spf_diagnostik_melden_fehler_unbekannte_spezifizierung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* spezifizierung);
void spf_diagnostik_melden_fehler_unbekannter_bezeichner(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t bezeichner);
void spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t bezeichner);
void spf_diagnostik_melden_fehler_datentypen_inkompatibel(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SEM_datentyp_t* dt1, struct SEM_datentyp_t* dt2);
void spf_diagnostik_melden_fehler_bezeichner_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_zirkuläre_abhängigkeit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_datentyp_ermitteln(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_rückgabe_fehlt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name);
void spf_diagnostik_melden_fehler_eigenschaft_nicht_in_schablone(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SEM_symbol_t* schablone, BIS_text_t eigenschaft);
void spf_diagnostik_melden_fehler_kompositum_ohne_schablone(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SEM_datentyp_t* datentyp, struct SYN_knoten_t* muster);
void spf_diagnostik_melden_fehler_unbekannter_datentyp(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name);
void spf_diagnostik_melden_fehler_arithmetischen_datentyp_erwartet(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_unbekannte_marke(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name);
void spf_diagnostik_melden_fehler_sicht_aus_liste(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_benamte_eigenschaft(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_alle_benamt(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_ungültiger_bereich_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SYN_knoten_t* ausdruck);
void spf_diagnostik_melden_fehler_nicht_benamte_eigenschaft_im_anonymen_kompositum(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_weiche_nicht_erschöpfend(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t detail);
void spf_diagnostik_melden_fehler_muster_oder_bindung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t name);
void spf_diagnostik_melden_fehler_variante(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_vertrag(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_generik(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_fremd(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_mehrfachbindung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_argumentzahl(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_kein_wert(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_nicht_aufrufbar(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_routinenwert(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_comptime_ergebnis(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_variadisch(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_feldstandard(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne);
void spf_diagnostik_melden_fehler_mit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);
void spf_diagnostik_melden_fehler_speicher_sicherheit(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t nachricht);

SPF_meldung_t* spf_meldung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_fehler_t* fehler);
// Heftet die Korrektur an die zuletzt gemeldete Meldung und liefert sie zum Ausfüllen
SPF_korrektur_t* spf_diagnostik_korrektur(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, g32 art);

#endif

