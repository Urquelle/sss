#ifndef __SPF_DIAGNOSTIK_H__
#define __SPF_DIAGNOSTIK_H__

#include "bis/feld.h"
#include "spf/fehler.h"
#include "spf/spanne.h"

struct SPF_syn_deklaration_t;
struct SPF_syn_ausdruck_t;
struct SPF_syn_anweisung_t;
struct SPF_syn_spezifizierung_t;
struct SPF_sem_datentyp_t;

typedef struct SPF_meldung_t SPF_meldung_t;
struct SPF_meldung_t
{
    SPF_spanne_t spanne;
    SPF_fehler_t* fehler;
};

typedef struct SPF_diagnostik_t SPF_diagnostik_t;
struct SPF_diagnostik_t
{
    BIS_feld_t meldungen;
};


SPF_diagnostik_t spf_diagnostik(BIS_speicher_t* speicher);
w32 spf_diagnostik_hat_meldungen(SPF_diagnostik_t diagnostik);
void spf_diagnostik_melden(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_meldung_t* meldung);
void spf_diagnostik_melden_fehler(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, SPF_fehler_t* fehler);
void spf_diagnostik_meldungen_löschen(SPF_diagnostik_t* diagnostik);
void spf_diagnostik_meldung_ausgeben(SPF_meldung_t m, FILE* ausgabe);
void spf_diagnostik_datei_verknüpfung_ausgeben(char* dateiname, g32 versatz, FILE* ausgabe);

void spf_diagnostik_melden_fehler_bezeichner(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t bezeichner);
void spf_diagnostik_melden_fehler_ungültiger_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_syn_ausdruck_t* ausdruck);
void spf_diagnostik_melden_fehler_datentypen_inkompatibel(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_sem_datentyp_t* dt1, struct SPF_sem_datentyp_t* dt2);
void spf_diagnostik_melden_fehler_unbekannte_deklaration(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_syn_deklaration_t* deklaration);
void spf_diagnostik_melden_fehler_unbekannter_ausdruck(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_syn_ausdruck_t* ausdruck);
void spf_diagnostik_melden_fehler_unbekannte_anweisung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_syn_anweisung_t* anweisung);
void spf_diagnostik_melden_fehler_unbekannte_spezifizierung(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, struct SPF_syn_spezifizierung_t* spezifizierung);

SPF_meldung_t* spf_meldung(BIS_speicher_t* speicher, SPF_spanne_t spanne, SPF_fehler_t* fehler);

#endif

